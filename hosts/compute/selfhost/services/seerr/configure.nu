# Initializes Seerr through its API: the setup wizard once, then the *arr servers, notification and user
# permissions on every run. Jellyfin users are imported, never removed.
let base_url = $env.SEERR_URL
let api_key = open $env.SEERR_API_KEY_FILE | str trim
let jellyfin_admin_username = open $env.JELLYFIN_ADMIN_USERNAME_FILE | str trim
let jellyfin_admin_password = open $env.JELLYFIN_ADMIN_PASSWORD_FILE | str trim
let radarr_api_key = open $env.RADARR_API_KEY_FILE | str trim
let sonarr_api_key = open $env.SONARR_API_KEY_FILE | str trim
let config = open $env.SEERR_CONFIG_FILE
let headers = [X-Api-Key, $api_key]

def api [path: string] { $"($base_url)/api/v1/($path)" }

def wait_ready [] {
  for attempt in 1..30 {
    print $"Waiting for Seerr... ($attempt)"
    try {
      http get (api "status") --max-time 2sec | ignore
      return
    } catch { sleep 2sec }
  }
  error make {msg: "Seerr failed to start after 30 attempts"}
}

def complete_setup_wizard [] {
  let r = http get (api "settings/public") --full --allow-errors
  let public_settings = if $r.status == 200 { $r.body } else { {initialized: false, mediaServerType: 0} }
  if ($public_settings.initialized? | default false) {
    print "Seerr is already initialized"
    return
  }
  let jellyfin_server_type = 2 # mediaServerType: 0 = NOT_CONFIGURED, 2 = Jellyfin
  let credentials = {username: $jellyfin_admin_username, password: $jellyfin_admin_password}
  if ($public_settings.mediaServerType? | default 0) == $jellyfin_server_type {
    print "Jellyfin already configured, completing initialization..."
    # Logging in without a hostname is enough once the server is configured.
    http post (api "auth/jellyfin") $credentials --content-type application/json | ignore
    print "  Logged in successfully"
  } else {
    print "Completing setup wizard..."
    let jellyfin = $config.jellyfin
    http post (api "auth/jellyfin") ($credentials | merge {
      hostname: $jellyfin.hostname
      port: $jellyfin.port
      urlBase: $jellyfin.urlBase
      useSsl: $jellyfin.useSsl
      email: $"($jellyfin_admin_username)@localhost"
      serverType: $jellyfin_server_type
    }) --content-type application/json | ignore
    print "  Jellyfin configured and admin user created"
  }
  http post (api "settings/initialize") {} --headers $headers --content-type application/json | ignore
  print "  Setup wizard completed"
}

def get_quality_profile_id [service_url: string, service_api_key: string, profile_name: string] {
  let profile = http get $"($service_url)/api/v3/qualityprofile" --headers [X-Api-Key, $service_api_key] | where name == $profile_name | get 0?
  if $profile == null { error make {msg: $"Quality profile '($profile_name)' not found"} }
  $profile.id
}

def ensure_arr_server [kind: string, cfg: record, api_key: string] {
  let endpoint = $"settings/($kind | str lowercase)"
  print $"Configuring ($kind) server..."
  let existing = http get (api $endpoint) --headers $headers | default [] | where name == $cfg.name | get 0?
  let payload = {
    name: $cfg.name
    hostname: $cfg.hostname
    port: $cfg.port
    apiKey: $api_key
    useSsl: $cfg.useSsl
    baseUrl: $cfg.baseUrl
    activeProfileId: (get_quality_profile_id $"http://($cfg.hostname):($cfg.port)" $api_key $cfg.activeProfileName)
    activeProfileName: $cfg.activeProfileName
    activeDirectory: $cfg.activeDirectory
    is4k: $cfg.is4k
    isDefault: $cfg.isDefault
    externalUrl: $cfg.externalUrl
  } | merge (match $kind {
    "Radarr" => {minimumAvailability: $cfg.minimumAvailability}
    "Sonarr" => {enableSeasonFolders: true}
    _ => {}
  })
  if $existing == null {
    http post (api $endpoint) $payload --headers $headers --content-type application/json | ignore
    print $"  Created ($kind) server: ($cfg.name)"
  } else {
    # id is read-only on the body: it belongs in the path only.
    http put (api $"($endpoint)/($existing.id)") $payload --headers $headers --content-type application/json | ignore
    print $"  Updated ($kind) server: ($cfg.name) -> ($cfg.hostname):($cfg.port)"
  }
}

def set_application_url [app_url: string] {
  http post (api "settings/main") {applicationUrl: $app_url} --headers $headers --content-type application/json | ignore
  print $"Application URL set to: ($app_url)"
}

def sync_jellyfin_users [users: record] {
  print "Syncing Jellyfin users..."
  let wanted = $users | values | get username
  let ids = http get (api "settings/jellyfin/users") --headers $headers
    | where {|u| ($u.username? | default "") in $wanted }
    | get id
  if ($ids | is-empty) {
    print "  No matching Jellyfin users to sync"
    return
  }
  let imported = http post (api "user/import-from-jellyfin") {jellyfinUserIds: $ids} --headers $headers --content-type application/json | default []
  if ($imported | is-not-empty) {
    print $"  Imported ($imported | length) users from Jellyfin"
  } else {
    print "  All configured users already synced"
  }
}

# Permission bits from Seerr's server/lib/permissions.ts.
const PERM_REQUEST = 32
const PERM_REQUEST_4K = 1024
const PERM_REQUEST_ADVANCED = 8192
const PERM_AUTO_APPROVE = 128
const PERM_AUTO_APPROVE_MOVIE = 256
const PERM_AUTO_APPROVE_TV = 512
const PERM_AUTO_APPROVE_4K = 32768
const PERM_AUTO_APPROVE_4K_MOVIE = 65536
const PERM_AUTO_APPROVE_4K_TV = 131072
const PERM_RECENT_VIEW = 67108864

const REQUEST_ALL = $PERM_REQUEST bit-or $PERM_REQUEST_4K
const AUTO_APPROVE_ALL = (
  $PERM_AUTO_APPROVE bit-or $PERM_AUTO_APPROVE_MOVIE bit-or $PERM_AUTO_APPROVE_TV bit-or $PERM_AUTO_APPROVE_4K bit-or $PERM_AUTO_APPROVE_4K_MOVIE bit-or $PERM_AUTO_APPROVE_4K_TV
)
# The bits this script owns; anything else Seerr granted is kept.
const MANAGED_MASK = ($REQUEST_ALL bit-or $PERM_REQUEST_ADVANCED bit-or $AUTO_APPROVE_ALL bit-or $PERM_RECENT_VIEW)

def configure_user_permissions [users: record] {
  print "Configuring user permissions..."
  let seerr_users = (http get (api "user") --headers $headers).results? | default []
  for wanted in ($users | values) {
    let user = $seerr_users | where {|u| ($u.jellyfinUsername? | default "") == $wanted.username } | get 0?
    if $user == null { error make {msg: $"Failed to find user: ($wanted.username)"} }

    mut managed = $REQUEST_ALL
    if $wanted.autoApprove { $managed = $managed bit-or $AUTO_APPROVE_ALL }
    if $wanted.advancedRequests { $managed = $managed bit-or $PERM_REQUEST_ADVANCED }
    if $wanted.viewRecentlyAdded { $managed = $managed bit-or $PERM_RECENT_VIEW }

    let current = $user.permissions? | default 0
    let desired = ($current bit-and (0xFFFFFFFF bit-xor $MANAGED_MASK)) bit-or $managed
    if $current == $desired {
      print $"  User '($wanted.username)' permissions already configured"
      continue
    }
    http put (api $"user/($user.id)") {permissions: $desired} --headers $headers --content-type application/json | ignore
    print $"  Updated permissions for '($wanted.username)'"
  }
}

def ensure_notification [] {
  let n = $config.notification?
  if $n == null { return }
  # The endpoint stores the body verbatim and answers 200 either way, so every key Seerr's default object
  # has is sent: a missing one (locale is read at send time) would only surface as a silent failure.
  http post (api "settings/notifications/ntfy") {
    enabled: true
    embedPoster: true
    types: $n.types
    options: {
      url: $n.serverUrl
      topic: $n.topic
      priority: 3
      locale: "en"
      authMethodUsernamePassword: false
      authMethodToken: true
      token: (open $env.NTFY_TOKEN_FILE | str trim)
      username: ""
      password: ""
    }
  } --headers $headers --content-type application/json | ignore
  print $"ntfy notifications: topic ($n.topic), types ($n.types)"
}

def main [] {
  wait_ready
  complete_setup_wizard
  set_application_url $config.applicationUrl
  ensure_notification
  ensure_arr_server "Radarr" $config.radarr $radarr_api_key
  ensure_arr_server "Sonarr" $config.sonarr $sonarr_api_key
  let users = $config.users
  if ($users | is-not-empty) {
    sync_jellyfin_users $users
    configure_user_permissions $users
  } else {
    print "  No users to configure"
  }
  print "Seerr initialization complete"
}
