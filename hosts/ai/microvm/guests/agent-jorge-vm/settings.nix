{
  stateRoot = "/var/lib/jorge";                    # the one persistent volume
  hermesRoot = "/var/lib/jorge/hermes";
  repo = "/var/lib/jorge/quero-ver/repo";          # checkout of main
  work = "/var/lib/jorge/quero-ver/work";          # the project's working data
  site = "/var/lib/jorge/site";                    # outside qv's private tree so the web server can read it
  apiPort = 8643;                                  # hermes API, beside Alfredo's 8642
  sitePort = 8080;                                 # the project's site, fronted by compute
  secondPort = 8081;                               # the project's second page, fronted by compute
}
