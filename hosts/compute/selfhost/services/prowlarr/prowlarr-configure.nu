# Initializes Prowlarr declaratively via the API:
# - Creates indexers if missing;
# - Reconciles applications and the notification on every run;
# - Forces an indexer sync to propagate changes to connected apps.
let base_url = $env.PROWLARR_URL
let api_key = open $env.PROWLARR_API_KEY_FILE | str trim
let radarr_api_key = open $env.RADARR_API_KEY_FILE | str trim
let sonarr_api_key = open $env.SONARR_API_KEY_FILE | str trim
let ntfy_token = open $env.NTFY_TOKEN_FILE | str trim
let config = open $env.PROWLARR_CONFIG_FILE
let headers = [X-Api-Key, $api_key]

def api [path: string] { $"($base_url)/api/v1/($path)" }

def wait_ready [] {
  for attempt in 1..30 {
    print $"Waiting for Prowlarr... ($attempt)"
    let r = try { http get (api "system/status") --headers $headers --max-time 2sec --full --allow-errors } catch { null }
    if $r != null and $r.status == 200 { return }
    sleep 2sec
  }
  error make {msg: "Prowlarr failed to start after 30 attempts"}
}

def ensure_tag [tag_name: string]: nothing -> int {
  let tag = http get (api "tag") --headers $headers | default [] | where label == $tag_name | get 0?
  if $tag != null { return $tag.id }
  let created = http post (api "tag") {label: $tag_name} --headers $headers --content-type application/json
  print $"  Created tag: ($tag_name)"
  $created.id
}

def ensure_indexers [] {
  print "Configuring indexers..."
  let indexers = $config.indexers? | default []
  if ($indexers | is-empty) { error make {msg: "No indexers defined."} }
  let existing_names = http get (api "indexer") --headers $headers | default [] | get -o name | default []
  let schemas = http get (api "indexer/schema") --headers $headers
  let app_profile = http get (api "appprofile") --headers $headers | get 0?
  if $app_profile == null { error make {msg: "No app profiles found in Prowlarr"} }

  # Best-effort: indexer creation fails intermittently upstream, so failures are reported and skipped.
  mut failed = []
  for idx in $indexers {
    # Create-only: an existing indexer is left as-is (change in the UI or delete-to-recreate).
    if $idx.name in $existing_names {
      print $"  Indexer exists: ($idx.name)"
      continue
    }
    let schema = $schemas | where definitionName == $idx.definitionName | get 0?
    if $schema == null {
      print $"  Indexer schema not found: ($idx.definitionName), skipping"
      continue
    }
    let custom = $idx.fields? | default {}
    let fields = $schema.fields | each {|f|
      let value = $custom | get -o $f.name
      if $value != null { $f | upsert value $value } else { $f }
    }
    let payload = $schema | merge {
      name: $idx.name
      enable: true
      appProfileId: $app_profile.id
      fields: $fields
      tags: ($idx.tags? | default [] | each {|t| ensure_tag $t })
    }
    let r = http post (api "indexer?forceSave=true") $payload --headers $headers --content-type application/json --full --allow-errors
    if $r.status not-in [200, 201] {
      print $"  Warning: Failed to create indexer ($idx.name): ($r.status) - ($r.body)"
      $failed = ($failed | append $idx.name)
    } else {
      print $"  Created indexer: ($idx.name)"
    }
  }
  if ($failed | is-not-empty) {
    print $"  Warning: Failed to create indexers: ($failed | str join ', ')"
  }
}

def ensure_applications [] {
  print "Configuring applications..."
  let applications = $config.applications? | default []
  if ($applications | is-empty) {
    print "  No applications configured"
    return
  }
  let existing = http get (api "applications") --headers $headers | default []
  let schemas = http get (api "applications/schema") --headers $headers
  for app in $applications {
    let app_api_key = match $app.implementation {
      Radarr => $radarr_api_key
      Sonarr => $sonarr_api_key
      _ => {
        print $"  Unsupported application implementation: ($app.implementation), skipping"
        continue
      }
    }
    let schema = $schemas | where implementation == $app.implementation | get 0?
    if $schema == null {
      print $"  Application schema not found: ($app.implementation), skipping"
      continue
    }
    let existing_app = $existing | where name == $app.name | get 0?

    # From the existing record when there is one, so server-set values survive.
    let base_fields = if $existing_app != null { $existing_app.fields } else { $schema.fields }
    let fields = $base_fields | each {|f|
      match $f.name {
        "baseUrl" => ($f | upsert value $app.baseUrl)
        "prowlarrUrl" => ($f | upsert value $app.prowlarrUrl)
        "apiKey" => ($f | upsert value $app_api_key)
        "syncLevel" => ($f | upsert value $app.syncLevel)
        _ => $f
      }
    }
    if $existing_app != null {
      let payload = $existing_app | merge {syncLevel: $app.syncLevel, fields: $fields}
      http put (api $"applications/($existing_app.id)") $payload --headers $headers --content-type application/json | ignore
      print $"  Updated application: ($app.name)"
    } else {
      let payload = $schema | merge {name: $app.name, syncLevel: $app.syncLevel, fields: $fields, tags: []}
      http post (api "applications") $payload --headers $headers --content-type application/json | ignore
      print $"  Created application: ($app.name)"
    }
  }
}

# Upserted every run, so a re-minted ntfy token reaches an existing notification too.
def ensure_notification [] {
  print "Configuring ntfy notification..."
  let name = "ntfy"
  let n = $config.notification
  let found = http get (api "notification") --headers $headers | default [] | where name == $name | get 0?
  let base = if $found != null { $found } else {
    let schema = http get (api "notification/schema") --headers $headers | where implementation == "Ntfy" | get 0?
    if $schema == null { error make {msg: "Ntfy notification schema not found"} }
    $schema | merge {name: $name, implementationName: "Ntfy", implementation: "Ntfy", configContract: "NtfySettings"}
  }
  let fields = $base.fields | each {|f|
    match $f.name {
      "serverUrl" => ($f | upsert value $n.serverUrl)
      "accessToken" => ($f | upsert value $ntfy_token)
      "topics" => ($f | upsert value $n.topic)
      "tags" => ($f | upsert value ($n.tags? | default ""))
      _ => $f
    }
  }
  let payload = $base | merge {
    enable: true
    fields: $fields
    onHealthIssue: true
    onHealthRestored: true
    onGrab: false
    onApplicationUpdate: false
  }
  # forceSave skips the save-time test, which would otherwise push a test notification on every run.
  if $found == null {
    http post (api "notification?forceSave=true") $payload --headers $headers --content-type application/json | ignore
    print $"  Created notification: ($name)"
  } else {
    http put (api $"notification/($found.id)?forceSave=true") $payload --headers $headers --content-type application/json | ignore
    print $"  Updated notification: ($name)"
  }
}

def sync_indexers [] {
  print "Syncing indexers to applications..."
  # forceSync: the *arr masks secret fields on read, so Prowlarr's change check cannot see that the API key
  # it embeds has rotated. Without this a key rotation silently leaves every indexer unauthenticated.
  http post (api "command") {name: "ApplicationIndexerSync", forceSync: true} --headers $headers --content-type application/json | ignore
  print "  Indexer sync triggered"
}

def main [] {
  wait_ready
  print "Prowlarr is ready"
  ensure_applications
  ensure_notification
  ensure_indexers
  sync_indexers
  print "Prowlarr initialization complete"
}
