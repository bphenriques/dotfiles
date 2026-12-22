## Forge

- Pull requests on the forge (Gitea) are a push, no token: `git push origin HEAD:refs/for/main -o topic=<topic> -o title="<title>" -o description="<one line>"`; the same topic again updates it.

## Notify

When the user asks to be told, or a background task ends while they may be away, send one line:
`curl -s -H 'Title: <repo>' -d '<what finished or what you need>' @ntfyUrl@`. The topic is public: never code,
secrets or private details.
