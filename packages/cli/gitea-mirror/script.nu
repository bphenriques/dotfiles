# Push main of each bare repo under --root to the same owner/repo on GitHub, one deploy key per repo.
def main [
  --root: path          # where the bare repos live, as <owner>/<repo>.git
  --known-hosts: path   # pinned github.com host key
  --keys: path          # deploy keys, created on first run
  ...repos: string      # owner/repo
] {
  mut failed = []
  for repo in $repos {
    let key = $keys | path join ($repo | str replace "/" "_")
    if not ($key | path exists) {
      ^ssh-keygen -q -t ed25519 -N "" -C $"gitea-mirror ($repo)" -f $key
      print $"($repo): add this deploy key on GitHub with write access: (open --raw $"($key).pub" | str trim)"
    }

    let dir = $root | path join $"($repo).git"
    if not ($dir | path exists) {
      print $"($repo): no such repository under ($root)"
      $failed ++= [$repo]
      continue
    }
    if (^git -C $dir rev-parse --verify --quiet refs/heads/main | complete).exit_code != 0 {
      print $"($repo): no main yet, skipped"
      continue
    }

    $env.GIT_SSH_COMMAND = $"ssh -i ($key) -o IdentitiesOnly=yes -o UserKnownHostsFile=($known_hosts) -o StrictHostKeyChecking=yes"
    let pushed = try { ^git -C $dir push $"git@github.com:($repo).git" refs/heads/main:refs/heads/main; true } catch { false }
    if not $pushed { $failed ++= [$repo] }
  }
  if ($failed | is-not-empty) { error make --unspanned { msg: $"push failed: ($failed | str join ', ')" } }
}
