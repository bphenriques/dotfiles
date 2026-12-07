let
  microvmTables = import ./microvms.nix;

  # Static DHCP IPs. I should have disabled DHCP but here we are.
  lan = {
    subnet = "192.168.1.0/24";
    gateway = "192.168.1.1";
    hosts = {
      laptop = "192.168.1.121";
      compute = "192.168.1.196";
      storage = "192.168.1.199";
      ai = "192.168.1.200";
      jetkvm = "192.168.1.195";
    };
  };
in
{
  inherit lan;

  dns = "1.1.1.1";

  ssh = {
    authorizedKeys = [
      "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVAlO96prn+GUtjuTTtxwK4/VkqU384sSt5k8KnzY2nFNMznAu9gXNVwf0RyFNMs4mSwRbM/aIBNKcD8LN4NxvUYWUEzy2S9XO/llj3Kgcyfuj6VerXA/5TibMq3wcuxeKovw0sD9TGWjCPPgg1MTZgmXYp1CDrTLRpDciAj0KWHl3Lw1BFA0/r5inFTQScrxC4s0NtLvsZvE9ZYjTCVpVcKpC4E6m0H/EpxiS/XSZugBYB6J6CJ/4PMnEqaYU4m4J64k5Wxd4tiGukZzFhml8AQfYtn/0F89fsWgeV+5KWR6ynurLGfBAWx7TRBlM8/+szFnx6ZSEph6bqq7On3eBAk/S1SUxkn749+/YrNZi00nXapbR7NS+WxmjhNtPDBSftPXx3UVcdKHBRH/b8El8jknMlwquITuNVEo4c+XqGiHfX8MyxuPmS5xFdpuvUTpnrI9HNSMtoUTOxbNreO9HtYmuB0n8Wlppqm9XUcPtiNto8taIKAW2bjR7nMSLHGY23aNz+WWShhyzjdEpZK43Nh6uM3H4QhoxbQQPGuVjL3yO9FPLwEDifDJT56vtjbGlO1o6KMbNVWEox7LWFWZ9xvMoo8mrIzP3dG7jvgPmoX0y5he/mS3olgcvrphtHRisfrGBauqgGhM5EPyrH71/rEJr8qACPyC3ocJmX4YVsnqc5Ol3zqoXVJdgdSAX8E33aoICJd9kF8YroVhBDTACw3nmBc9Z6cDWj+tdj7m9z+UH34fw13sUc/lSTesNYE5UZT+MOoAiJH9wGcKGrn6ooCM4WHRq8A9GbWFnwMpm9j1hF/ICvCtsCeJRrg3YqWenfqYtAUx2astJtQmaL6AFedsNLXj6EfVjdwe6S0J5C2EyHwhNMIkpwhbKlxH4Q3m7DVLu1FkdrQdo6KoJhA8AnW01uu4BrLRWQPPAkgj5VTUeMqCK1GVp6N/a+BpxjazvnrkF/Ts+KCu9Jk/oB2dJE1NenJ/KdAPmUr8mGO96uHQg0jeKROb8X7QwVEEfFir85DdfqC6paqVNC16yLm7GESQI/0eQ3rvF1wZHTUFRY9GtTl9GWbaf5zFSFfzgclFQsiVbVj0dBCGRoHioPEl4RQAEvnAinODtOO8njlU8zvT9IKiJMITZ+M11fcTCT6TdwRM+FvdJ9JIeApK1KIh2E4kbA9pIzl9VbSohqly3jCLMvBhi01Z5f3eDyaPDGYfN6VrxjRTsHbVhZqX5iAa+ze+V1sbFSwfJSWT19QExgrRXlwAmGoXqCu+JRd4c0WO2z+Sn6FJywM7RBRdb3v8bmMq0eGMf6PNaPUvxHtghJnmxA6LKvqdJnNjNfyvOx/yiC2IBH/v6ngppfiuSg8dKS4ODzNbvqwrdMN/Qiv+yiD6g1GWJShEhTecYDFCTKu6hm7Lv7EKIEuJBWUjUjBntkJpH3xP51EGpL+7i33NpF+Nlnmk5MetMvi0pP4ISgkVX4lp/U0O33aWJDYs7uQ7jer/mJi23noXv3CodvHezOC6DEZf+8WPEa+sobROkbtcpB1E4/TO5VUsng9lusd/WW0YSf5qDVyYV2smK09ncX9/TS9bK+h02sqDrNfWdcH0dASUf6h+nvrGBI0v3dScu8/5sHKjlH/4CQ04ppYQyxvDfa0DbJ/eUyuTDGRCaGi+niiK82MI5sjW8Tl+4htzBIs9q2KqpPLp4T7xqpB+MSdmggOaFjDG4OixnB/yg01JouLK8G7VyZTrsrWKtSjJzk6OOsgASi/Jw2By9Gm5WqOrlhuwVDLtaXND826OkddML0 laptop"
    ];
  };
  location = {
    latitude = 38.736946;
    longitude = -9.142685;
  };
  ups = {
    name = "storage";
    host = lan.hosts.storage;
  };
  microvms = builtins.mapAttrs (_: table: builtins.mapAttrs (_: g: g.ip) table.guests) microvmTables;
  microvmSlots = builtins.mapAttrs (_: table: builtins.mapAttrs (_: g: builtins.intersectAttrs { stateRoot = null; ports = null; } (g.slot or { })) table.guests) microvmTables;

  # Required to define how transmission maps downloads to folders and enable declaratively adding them.
  downloadCategories = {
    radarr = "radarr";
    sonarr = "sonarr";
  };

  # Split by urgency, the only thing a subscriber can mute, plus public for sharing. Only media and public are readable without an account.
  notifyTopics = {
    admin = false;
    backup = false;
    download = false;
    project-quero-ver = false;
    media = true;
    public = true;
  };

  agents.alfredo = {
    serviceAccount = "personal-agent";
    displayName = "Alfredo";
  };

  ai = {
    endpoint = {
      host = lan.hosts.ai;
      port = 11434;
    };
    speechEndpoint = {
      host = lan.hosts.ai;
      port = 8090;
    };
    assistantEndpoint = {
      host = microvmTables.ai.guests.agent-alfredo-vm.ip;
      port = 8642;
    };
    agentModel = "qwen3.8-flash-next";
    codingModel = "qwen3.8-flash-next";
    uncensoredModel = "qwen3.8-27b-uncensored";
    imageModel = "qwen-image-2.1-turbo";
    embeddingModel = "embeddinggemma-2";
    rerankModel = "qwen3-reranker-0.6b";
    contextLength = 131072;             # per session; Hermes needs >=64K, 256K x2 overflows the GPU cap
  };

  forge.sshEndpoint = {
    host = lan.hosts.compute;
    port = 2222;                        # gitea's built-in SSH, beside the host's own on 22
  };
}
