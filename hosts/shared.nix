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
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIBETAZZTh/Czemis4B6JKqySKLqWn5IUPqIvaJbEIe/3 laptop"
      "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVAlO96prn+GUtjuTTtxwK4/VkqU384sSt5k8KnzY2nFNMznAu9gXNVwf0RyFNMs4mSwRbM/aIBNKcD8LN4NxvUYWUEzy2S9XO/llj3Kgcyfuj6VerXA/5TibMq3wcuxeKovw0sD9TGWjCPPgg1MTZgmXYp1CDrTLRpDciAj0KWHl3Lw1BFA0/r5inFTQScrxC4s0NtLvsZvE9ZYjTCVpVcKpC4E6m0H/EpxiS/XSZugBYB6J6CJ/4PMnEqaYU4m4J64k5Wxd4tiGukZzFhml8AQfYtn/0F89fsWgeV+5KWR6ynurLGfBAWx7TRBlM8/+szFnx6ZSEph6bqq7On3eBAk/S1SUxkn749+/YrNZi00nXapbR7NS+WxmjhNtPDBSftPXx3UVcdKHBRH/b8El8jknMlwquITuNVEo4c+XqGiHfX8MyxuPmS5xFdpuvUTpnrI9HNSMtoUTOxbNreO9HtYmuB0n8Wlppqm9XUcPtiNto8taIKAW2bjR7nMSLHGY23aNz+WWShhyzjdEpZK43Nh6uM3H4QhoxbQQPGuVjL3yO9FPLwEDifDJT56vtjbGlO1o6KMbNVWEox7LWFWZ9xvMoo8mrIzP3dG7jvgPmoX0y5he/mS3olgcvrphtHRisfrGBauqgGhM5EPyrH71/rEJr8qACPyC3ocJmX4YVsnqc5Ol3zqoXVJdgdSAX8E33aoICJd9kF8YroVhBDTACw3nmBc9Z6cDWj+tdj7m9z+UH34fw13sUc/lSTesNYE5UZT+MOoAiJH9wGcKGrn6ooCM4WHRq8A9GbWFnwMpm9j1hF/ICvCtsCeJRrg3YqWenfqYtAUx2astJtQmaL6AFedsNLXj6EfVjdwe6S0J5C2EyHwhNMIkpwhbKlxH4Q3m7DVLu1FkdrQdo6KoJhA8AnW01uu4BrLRWQPPAkgj5VTUeMqCK1GVp6N/a+BpxjazvnrkF/Ts+KCu9Jk/oB2dJE1NenJ/KdAPmUr8mGO96uHQg0jeKROb8X7QwVEEfFir85DdfqC6paqVNC16yLm7GESQI/0eQ3rvF1wZHTUFRY9GtTl9GWbaf5zFSFfzgclFQsiVbVj0dBCGRoHioPEl4RQAEvnAinODtOO8njlU8zvT9IKiJMITZ+M11fcTCT6TdwRM+FvdJ9JIeApK1KIh2E4kbA9pIzl9VbSohqly3jCLMvBhi01Z5f3eDyaPDGYfN6VrxjRTsHbVhZqX5iAa+ze+V1sbFSwfJSWT19QExgrRXlwAmGoXqCu+JRd4c0WO2z+Sn6FJywM7RBRdb3v8bmMq0eGMf6PNaPUvxHtghJnmxA6LKvqdJnNjNfyvOx/yiC2IBH/v6ngppfiuSg8dKS4ODzNbvqwrdMN/Qiv+yiD6g1GWJShEhTecYDFCTKu6hm7Lv7EKIEuJBWUjUjBntkJpH3xP51EGpL+7i33NpF+Nlnmk5MetMvi0pP4ISgkVX4lp/U0O33aWJDYs7uQ7jer/mJi23noXv3CodvHezOC6DEZf+8WPEa+sobROkbtcpB1E4/TO5VUsng9lusd/WW0YSf5qDVyYV2smK09ncX9/TS9bK+h02sqDrNfWdcH0dASUf6h+nvrGBI0v3dScu8/5sHKjlH/4CQ04ppYQyxvDfa0DbJ/eUyuTDGRCaGi+niiK82MI5sjW8Tl+4htzBIs9q2KqpPLp4T7xqpB+MSdmggOaFjDG4OixnB/yg01JouLK8G7VyZTrsrWKtSjJzk6OOsgASi/Jw2By9Gm5WqOrlhuwVDLtaXND826OkddML0 laptop"
    ];
    hostKeys = {
      compute = "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVAumEJX+/CYK3qeCnzrdVJ4/sXV2EjbX7PXsMUzRXKFbxuUF99C3dKEgkGWujauVP66nFBNDFViwR43xIVHJA6oVtZ9eaaimkHhGd+qWyOUh/ir6P5Pn+WoEdPX252ZpPWSD+sWST1U1JFXPAdvISPQvbzesO0/uPG99YhwQyz4yywRMOCVnp6MTEKsUEtF/g82arwJI/+osiZ0Tu1YxSg8AdJ9JPRInkHpsUEUk1nXOVttvd0nQ1giwcqu9S69a6ew+KR+DM7TcP47fomhW9FOPtE/lmoZsASpQ6nZYJ9gaOZ6oO9UnHYlpBmhtedKIDoYW48LreKC8Y/B5Ehiup7eJzmFMWv/b7/mRm1EivvvGCYzzKbO44IefA+EoDeO5KwVXpeBHFLM5jbeUECadCctrQwdNj0qTeTTXJ0TNlEClrjLIJCNqfzHqttv809cmaPnkldMAUSB4SIzKKUfKm1Z3htI/sX5YqsV5JClbLfESG1quOdlG51KqImCfmZ0P0/cItKd3Q8AZHoaseRQel/PFAEP/ELkujMc9852P+Noi7FWb7UGRyjBRskpn0jlS2lFPZ+Kf8U9rMhe1FemekX3Oc9nxbeAGosOnbEczKlBj2SW6Yy9Q1z2QLXapdpPdEbEvxOBEGcSM3l6aANNSojAnLo+WPz79g4GpkgstlYcvRGiy6edA82gK/Fe16KTWL1neas8T8iT52WE5hnf7aFTFd74pimRH+R/E/tOaxI0iDHP4NseFuTVelIik6qQrwGbYmKq8TlCkc41hPpU62hP7qN68iyX5sQDoveWtVvVngiUaRhBuF3IKttNXoiGcn6bnaDm7OouWlVTUY2lYU+35dbt+SDDRbfVwfuSljt7hqxAfFcVEifssT7bTzJG6eQtKMQh39U/7FevNRix3VmVqW/XyeupBd10VR2KBq4Dwnhaikw+1OltRGexHclDyu0MhBJc7LrznA6csPbblnz8wm6H/50PIoW2+jwzxmXbVeRS0BzxYZilLlg82udykJAoGt6SHG5VBg/aydzLtcsnmJpJ2ugJ46rb4s5NfGpwbcGb9Bsdbc/ktOdlkkkTEW0oJ3XNpXhKchqvoIJT/X8SvXofGzlzHuLQ9Z+g3Ba8+bjdvwORCAXSOCkRvUUuUqATP0SY+e3X0GXAd8ZcAtFQppsbgZEc0I2K9YSnVP0ax4LBfWGJKYwQ5OlQBYNPnBiFDvWo0MxlV7AoBKZ4azyDQo3dqhdOIoKldcq0nZ+3lVguly/2nONpdR8HFyBJ3XNxTkqVwkkzIYBHvzKBTHZ8FQ4qWbvoRuSbJ4kVJd/ByT9SBZfY51xJVS4G4TIBDi/LzPl2oQgEw7yDfmLyIlIYXoSbgnpHa0A7e21sDfwz0GEUYojQCc1Py1HFxdgU9x93cOijRruoTukVZ/IR2tmrH/SXekZ/agrgVptYTEE8YaJSKgOIgdqPy7fL22gg6krzz93Bv6Q9N+4PkpdV1+78zU15Og/90gvfu1XAZhp+eoSjTl8qJUUXYpAs18J1K4uj4YXRpu1PYF/sYzEYW2w0E5iehJiQgcPCcmF3W2sQmVyhx5hkOII9IZRMA3MEKTLd5jshttLvOF3lQdw1cMIIxfcbmf9eTtDZcfOOvgHb6n4ppSLnfqjFItIs7aaT6N1fr2mYqEaq8GxX5k39Y4DdlmikQ41NYGZVKY11TKk1EIkCBX6HzeTwdz4yg9vEvjudEeqTrYqjeHHp2hrSc6VwGK0Qh68YC98Vm42V9rCdOKP1Wco3pJRTwjYdk5hjUmx";
      storage = "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVAp7U7E4Q+wtPBKtYucwLlHy9PzxSVUfr4S68ceBqIFv3/WUZrxj1AAhuIu66obESp0NoWSFq13xfvksxaQLNZfw+b0M0o+LbqcihsDjn9jma+DTvh82TwoZCydvD99Ddejs9Gy2NEK3Nlaa/HXEI9I9PAARHwprIAevCC4w6TqCIRdf4ZPjYSx5jAdvUPDKfLVvUja3XqeIDybqUxJDqycXD8VzR7Y/XbNBkXcpQGIuoKIlaH0XfmREy7V1h1L04AEI02ff1P4CvolpJD9CWXwNeXVAgGDn9pWkdnVJYW1kUu/sNzKhiZGbzgArjZyuVE3otAVyHZrIVQ8yPIdvZMeV5rOr8HmvkuIEG69kez+2Xv/6VzQqyF4laPOTAHMHbERAc3maxKzspZ0OoxWu042zRTZKoI3eV4ovFH3E5+DHxB7Wpf6bZQb/nM+rRqZQvFLCtVUXvb3fCx4m2EsK5F1k+b3NHQWeXKHCdwp04wsFxOlBVs8qRbSzC3aikVufW8qJZwDnYNvGxH4iN3TDgTcjmTVOHaB5h17f/SbRe/DWqQ5ZJXQniobbcDvkA2s/3qvK4BNjTYiZ2m1w6WCWFbvgDPB5AYM6MPSOd2PWnQ/J9yBgvoao9cVOh2rKcq/GyKRo0WljnG9HVm4R+UeHHsQ2leIc0InR8Okha4+syG8U+QBNomBoj+WwAyH2ekB6oGI0wtYrsszmc8PLsUzkcvmUBVZ33Idah8RmfVc5dCx5m5ved8Fi9/PITr2OsZ9YEt6imkLZESL8mZxoqtHvU+YK+IYZ2YHpcrrJLrzCuZRO2/OhVyW6qbGurwnR/jRKaJa96ivKxDb0eSXHP2w+LrSOG5MZCLUZzqLIT4Vm9uFfj+qvUV2Z3wYglDFRWk3s8878kBbKGqUZZUZsoJDobD4a6FZWegyp2PqWO9C56QkHp1t23ouJ3Z64jSZR9BfBWsbFFkSbL6td3IWw8yd6YZFx4wrtGFhu0Hs1yXfSLvPpQvFRKBQ2MoaZBz6QNLKbsi4+XEQ2gO0mUKhwa7oE+l3qparS2fvCStre0b1vMkb5LsdBtwhY8CHu6OH8guY/OIiGs5jvdaesMxshxdUxALoNNLYx2jUQhVh6SohIW9JZsB1xq6VQvUXq7pij1k0xKckleyjwMaPVUPF0HHX4tD+efR0mGkC9K7xjxph7rX/cmFmQ1fVzjYiJ/7LZDfur37b1wusuPkU4ZFeJuoTbH2L1A898KFsUIls0rCUeT3vYzDSegIQQfsMVFkfVgzJk1WoFhoZezHiO8fpEfuQObZeoi8DCvdTvIhDQkD9ednTTQtzu2k/VUiecurfQysBuIFqd3CKXrJ4b/NCAMMoU9Nhld+Gnj/+TFacdMjNU1FE/7T6Zg8NZLww0Pfc4pC2RFwLRa9q9sCPqTS4IxwAoE4dw1hHm9qNfui8Se3pyIwp/LPWyC6L8Se3BdWLOa9mmmiMSrQiaak4trQRrsQ2utDgd4b/Vc1iTj3P6iP0y0QTcmpz1wnA5/VSBWlDyj8dl8lGPtZHmOgjrq4mHwfhem85rPfs7QgNW/XVb3x37Lyd+1rhbeftQIXkCfvupzQsCCG43tls5UzZ3god5M1xFnMYFnHvJUnA9EwIhEFXWDsylgZIWRLK1wP0bsITiaJRZRAkuCremWcOIiauvHfiAtT5X8IuSApKp5gmhcxerd36KBUtC0uWPSFK38RBctzWVfAJe721tw0DlI64WFPWDFnI4BtWkm7Kn3bqM1h1xCi56zifTH1mD2AnOkFnVJXbYVh";
      ai = "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVArLZwPPkmVxi+Tdqv/V+Dr6s2jLX87P3pYSJd9Q3y5vnT2ySFCb8CuK77FO10p2qxL9A/nZpxqidpT1AHDQiuf0KG7/stS3veuauS4BsXqWlnDMxNE6TnSPwr7XcgmmBrK1+1ILqgRkTTj0vAxEKtv82JB4WUtzCR+RPALzmKdciAzOHAzzKNqWAb6z4SEj/mzl5EglMUv6+KRBBUiSmHTOrGgyBfdpRtJ4Cnod3cF//IcDYP+na4dVaPtCzr0M1rn/CBqTAldVvQk39MdAEM9uOlDd86Otl47zbGLxFZJ9oJOFzHPD1pOZcWXxtugFaqTgUr1iXVYd36gfBLkaKLhymqV1oZ/p66+xwbuV2GfCeu6OJDb2F6cOaoXQ7x2lN3QhofO/HWNFKLFquEHzSmT12ikSTUOUk54QogMsFMrIrPtKzp6H68VeRDblb5tk1Dc0R+6VNtOpfqAMd3CD2ujcyp8JyEMg8MnO14tzrFQXJS4urDJea3kQpaTwok//qJfDkv9we+I3xlAz9TAmmX9oEUGYZxHIhDAZh0NcvbnVhrbNevvRKSid3vXNrOn+enR32U5eAw3w0jYGrhrcXzqKtNwg34Z+Mr/ZFoGGqVFPH8iPI4WmKKCo/m/9MrPoMq6ehl0FDGjyTEG1fGjv06YKdprqnpbkpNIb++LhIhz2tYDwwwvFl74X4+K11nZP0ik/eOsJyeJLRl++KQEukOUjKEYYYX1hJjZa4FyeLAxAF8v7KIFgbV9ls8pY/x+KCIBU2I9AeV1QhcQpDuU/i+fq+5Baf0mJtwfel0y4GnW82FZr4IDaYw/lqrWvBTlLSMH2jn/YyHp7lEtPXvrjbsVapq4Ubo729MxEWBkz45ckgu7+Bm8/QN1tTxT7U0WASMuzd7q6EAaGoK8pNDl5N8st+LdETt2e/UYw65cqthg/Ka0l8TPqqp7lBweib+bTV8gHdToFw5ONFxRY3Q7VrsV4Sy2EjNfah6kPIZ1AXYRbB/NrnLwingONJAsU1GnYKvHrbTcM1ESgF06ltOFovyodrx9VBALSsnP559RMgAogzXrkWohCWlRHObPPaArEm23Eh6VkH6v9bXZh5qeYGKHp7SVa1/V1J8tQ7bWc2toSf1SsxRtgbjXgp6Vw8IvnDwoi/YfQ7ARncyuNWiaSOCh+RQac3fBllP89LHBpdDVJW4gOU43OhKZ5M/lX9CiN4D6xJ0vUycYo5uOT/kg4J6WdqJfIJHjL9vNxpsv3X6XLX9/DSPuub6rGWGqkAPsrLIcvMPfSjP4DhXiiTfTEboy2pI8XfDbjpsmsbK3j0edNJ3zI0uaxWjw3982+O7vp3ZuNuT07f7X0BQt+gc6k7mVNklgc3dOYWAawd8asnBJkf4Xylm3+eyrFCXPg7Rdc2YNwagNxKj65FCnJhinhs/x/BvQ2xq1mBxnxeF9RdvR4dDklFAcMJFx67IJx3tHH+RDcYVczh0bWW/82tQcQfYI+hl4+cE2/8CpLyEQRstw+tQ+r1YQtH6ad9X4FYwLdbP1gieCHUtSpYm5yyuwytzrUmRcfHvrhv/SNSSut9Bf7PWN3DjRLvAuCa5EiALet0cIdBmkp6vIN/xT6UB6d20kzDtpXksV5g1+FcpfTMGQgBeSmekfjX6uBUIdgusqjpXj/AT/vzg4ZFuZQk74tkE3tn1AM/BK0EzxMijD254CV+/51VRC9O+1F0ep05o+VEhNbX8QrMXcaZ6asp5OIgsJDSUJpyGQclcD3/ZJ03YsjSTKIDJetqCWXk0NYxVIvtp";
    };
  };
  location = {
    latitude = 38.736946;
    longitude = -9.142685;
  };
  ups = {
    name = "storage";
    host = lan.hosts.storage;
  };
  microvms = builtins.mapAttrs (_: table: builtins.mapAttrs (_: g: g.ip) table.guests) microvmTables; # Used to seed /etc/hosts and ssh jump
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
    model = "qwen3.8-flash-next";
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
