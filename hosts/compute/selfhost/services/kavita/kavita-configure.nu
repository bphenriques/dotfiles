let base_url = $env.KAVITA_URL
let config = open $env.KAVITA_CONFIG_FILE

def wait_ready [] {
  for attempt in 1..60 {
    print $"Waiting for Kavita... ($attempt)"
    try {
      http get $"($base_url)/api/health" --max-time 2sec | ignore
      return
    } catch { sleep 2sec }
  }
  error make {msg: "Kavita failed to start after 60 attempts"}
}

# 400 means the account already exists.
def register [username: string, password: string, email: string] {
  let body = {username: $username, password: $password, email: $email}
  let r = http post $"($base_url)/api/Account/register" $body --content-type application/json --full --allow-errors
  if $r.status == 200 {
    print $"  Registered ($username)"
  } else if $r.status != 400 {
    error make {msg: $"Failed to register ($username): ($r.status) - ($r.body)"}
  }
}

def login [username: string, password: string] {
  (http post $"($base_url)/api/Account/login" {userName: $username, password: $password} --content-type application/json).token
}

def get_libraries [headers: record] { http get $"($base_url)/api/Library/libraries" --headers $headers }

def get_users [headers: record] { http get $"($base_url)/api/Users" --headers $headers }

def ensure_libraries [libraries: list<any>, headers: record] {
  let existing = get_libraries $headers
  for lib in $libraries {
    let found = $existing | where name == $lib.name | get 0?
    if $found == null {
      http post $"($base_url)/api/Library/create" {
        name: $lib.name
        type: $lib.type
        folders: $lib.folders
        folderWatching: true
        includeInDashboard: true
        includeInRecommended: true
        includeInSearch: true
        manageCollections: true
        manageReadingLists: true
        allowScrobbling: false
        enableMetadata: true
        metadataProvider: $lib.metadataProvider
        fileGroupTypes: $lib.fileGroupTypes
        excludePatterns: []
      } --headers $headers --content-type application/json | ignore
      print $"Created library: ($lib.name)"
    } else {
      # Only name, type, folders and file groups are declared; the rest keeps whatever the UI set.
      http post $"($base_url)/api/Library/update" {
        id: $found.id
        name: $lib.name
        type: $lib.type
        folders: $lib.folders
        fileGroupTypes: $lib.fileGroupTypes
        folderWatching: ($found.folderWatching? | default true)
        includeInDashboard: ($found.includeInDashboard? | default true)
        includeInSearch: ($found.includeInSearch? | default true)
        manageCollections: ($found.manageCollections? | default true)
        manageReadingLists: ($found.manageReadingLists? | default true)
        allowScrobbling: ($found.allowScrobbling? | default false)
        allowMetadataMatching: ($found.allowMetadataMatching? | default true)
        enableMetadata: ($found.enableMetadata? | default true)
        removePrefixForSortName: ($found.removePrefixForSortName? | default false)
        inheritWebLinksFromFirstChapter: ($found.inheritWebLinksFromFirstChapter? | default false)
        metadataProvider: ($found.metadataProvider? | default $lib.metadataProvider)
        defaultLanguage: $found.defaultLanguage?
        excludePatterns: ($found.excludePatterns? | default [])
      } --headers $headers --content-type application/json | ignore
      print $"Updated library: ($lib.name)"
    }
  }
}

def apply_settings [library_map: record, headers: record] {
  let current = http get $"($base_url)/api/Settings" --headers $headers
  let server = $config.server
  let oidc = $config.oidc
  let desired = $current | merge {
    hostName: $server.hostName
    allowStatCollection: $server.allowStatCollection
    enableFolderWatching: $server.enableFolderWatching
    # OIDC signs users in only; roles and libraries are reconciled below.
    oidcConfig: ($current.oidcConfig? | default {} | merge {
      providerName: $oidc.buttonText
      provisionAccounts: $oidc.provisionAccounts
      syncUserSettings: $oidc.syncUserSettings
      defaultRoles: $oidc.defaultRoles
      defaultLibraries: ($oidc.defaultLibraries | each {|name| $library_map | get $name })
      defaultAgeRestriction: $oidc.defaultAgeRestriction
      defaultIncludeUnknowns: $oidc.defaultIncludeUnknowns
      autoLogin: $oidc.autoLogin
      disablePasswordAuthentication: $oidc.disablePasswordAuth
    })
  }
  if $desired == $current {
    print "Settings already match"
    return
  }
  http post $"($base_url)/api/Settings" $desired --headers $headers --content-type application/json | ignore
  print "Settings updated"
}

def update_user [user: record, roles: list<any>, library_ids: list<any>, age_restriction: record, headers: record] {
  http post $"($base_url)/api/Account/update" {
    userId: $user.id
    username: $user.username
    email: ($user.email? | default "")
    roles: $roles
    libraries: $library_ids
    ageRestriction: $age_restriction
    identityProvider: $user.identityProvider
  } --headers $headers --content-type application/json | ignore
}

# defaultLibraries only applies when an OIDC account is first provisioned, so existing ones are reconciled here.
def reconcile_oidc_users [library_map: record, headers: record] {
  let oidc = $config.oidc
  let admin_usernames = $config.oidcAdminUsernames? | default []
  let expected_library_ids = $oidc.defaultLibraries | each {|name| $library_map | get $name } | sort
  let expected_age = {ageRating: $oidc.defaultAgeRestriction, includeUnknowns: $oidc.defaultIncludeUnknowns}

  # identityProvider: 0=Kavita, 1=OIDC
  for user in (get_users $headers | where identityProvider == 1) {
    let expected_roles = if $user.username in $admin_usernames { ["Admin"] } else { $oidc.defaultRoles }
    let current_age = $user.ageRestriction
    let matches = (
      ($user.libraries | get id | sort) == $expected_library_ids
      and ($user.roles | sort) == ($expected_roles | sort)
      and $current_age.ageRating == $expected_age.ageRating
      and $current_age.includeUnknowns == $expected_age.includeUnknowns
    )
    if $matches {
      print $"  OIDC user '($user.username)' already up to date"
    } else {
      update_user $user $expected_roles $expected_library_ids $expected_age $headers
      print $"  Updated OIDC user '($user.username)': roles=($expected_roles), libraries=($oidc.defaultLibraries), ageRestriction=($expected_age)"
    }
  }
}

def provision_local_users [library_map: record, headers: record] {
  let local_users = $config.localUsers? | default []
  if ($local_users | is-empty) {
    print "  No local users configured"
    return
  }
  for user in $local_users {
    let password = open ($env.CREDENTIALS_DIRECTORY | path join $user.passwordCredential) | str trim
    if (get_users $headers | where username == $user.username | is-empty) {
      register $user.username $password ($user.email? | default "")
    }
    let kavita_user = get_users $headers | where username == $user.username | get 0?
    if $kavita_user != null {
      let library_ids = $user.libraries | each {|name| $library_map | get $name }
      update_user $kavita_user $user.roles $library_ids {ageRating: -1, includeUnknowns: true} $headers
      print $"  Updated '($user.username)': roles=($user.roles), libraries=($user.libraries)"
    }
  }
}

def main [] {
  wait_ready
  print "Kavita is ready"

  let password = open $config.adminPasswordFile | str trim
  register "admin" $password ""
  let headers = {Authorization: $"Bearer (login $config.adminUsername $password)"}

  ensure_libraries $config.libraries $headers
  let library_map = get_libraries $headers | each {|lib| [$lib.name $lib.id] } | into record

  apply_settings $library_map $headers

  print "Reconciling OIDC users..."
  reconcile_oidc_users $library_map $headers

  print "Provisioning local users..."
  provision_local_users $library_map $headers
  print "Kavita configuration complete"
}
