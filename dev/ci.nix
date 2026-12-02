{ lib, ... }:

let
  actions = {
    checkout = "actions/checkout@3d3c42e5aac5ba805825da76410c181273ba90b1"; # v7
    install-nix = "cachix/install-nix-action@382a9ed9481c7c1f94f68b72ef105b3417c73877"; # v32
    cachix = "cachix/cachix-action@38b082610b782e7e93e209c35fd730d399dee866"; # v17
    cache = "actions/cache@55cc8345863c7cc4c66a329aec7e433d2d1c52a9"; # v6.1.0
  };

  cacheStore = "https://terlar.cachix.org";

  checkNames = [
    "build-config"
    "build-config-pgtk"
    "build-env"
    "build-env-pgtk"
    "build-home-configuration"
  ];

  nixSetup =
    {
      skipPush ? false,
      nixCache ? true,
      saveNixCache ? true,
      githubToken ? null,
    }:
    {
      block = "nix-setup";
      inputs = {
        authToken = "\${{ secrets.CACHIX_AUTH_TOKEN }}";
      }
      // lib.optionalAttrs skipPush { inherit skipPush; }
      // lib.optionalAttrs (!nixCache) { nixCache = false; }
      // lib.optionalAttrs (!saveNixCache) { saveNixCache = false; }
      // lib.optionalAttrs (githubToken != null) { inherit githubToken; };
    };
in
{
  first-ci-kit = {
    profiles.pre-commit.packages = ps: [ ps.pre-commit-ci ];

    profileRegistry.file = "dev/profile-registry.json";

    profileCache = {
      url = "https://terlar.cachix.org";
      warmup = {
        enable = true;
        uploadFlakeInputs = true;
        uploadCommand = "cachix push terlar";
        flakeInputsDirs = [
          "."
          "./dev"
          "./lock"
        ];
        pipeline = "profiles";
        jobName = "cache-profiles";
        job = {
          github-actions.name = "Cache CI profiles";
          branches.default.triggers = {
            onPush = true;
            onMergeRequest = true;
          };
          steps = [ (nixSetup { saveNixCache = false; }) ];
        };
      };
    };

    pipelineDefaults.github-actions = {
      defaultRunsOn = "ubuntu-latest";
      pathTriggers.enable = true;
      checkoutAction = actions.checkout;
      stepBlocks.mode = "native";
      settings.concurrency = {
        group = "\${{ github.workflow }}-\${{ github.event.pull_request.number || github.ref }}";
        cancel-in-progress = true;
      };
    };

    stepBlocks.nix-setup = {
      description = "Install Nix and configure the cachix cache";
      inputs = {
        authToken.description = "Cachix auth token";
        skipPush = {
          description = "Do not push to the cache";
          default = false;
        };
        nixCache = {
          description = "Cache Nix fetches and evaluations (~/.cache/nix)";
          default = true;
        };
        saveNixCache = {
          description = "Save Nix fetches and evaluations cache on miss";
          default = true;
        };
        githubToken = {
          description = "GitHub token for Nix fetches";
          default = "";
        };
      };
      steps =
        { inputs }:
        [
          {
            github-actions = {
              name = "Install Nix";
              uses = actions.install-nix;
              "with" = {
                install_url = "https://releases.nixos.org/nix/nix-2.33.0/install";
                github_access_token = inputs.githubToken;
                extra_nix_config = "accept-flake-config = true";
              };
            };
          }
          {
            github-actions = {
              name = "Nix cache (cachix)";
              uses = actions.cachix;
              "with" = {
                useDaemon = true;
                name = "terlar";
                extraPullNames = "nix-community";
                inherit (inputs) authToken skipPush;
              };
            };
          }
          {
            github-actions = {
              name = "Prefetch archive lock";
              "if" = "hashFiles('lock/archive.lock') != ''";
              run = "nix eval --impure --json --expr 'builtins.mapAttrs (_: v: (builtins.fetchTree v.archive).outPath) (builtins.fromJSON (builtins.readFile ./lock/archive.lock))' >/dev/null || echo '::warning::archive lock prefetch failed'";
              shell = "bash";
            };
          }
          {
            github-actions = {
              name = "Cache Nix fetches and evaluations";
              "if" = "inputs.nixCache == 'true' && inputs.saveNixCache == 'true'";
              uses = actions.cache;
              "with" = {
                path = "~/.cache/nix";
                key = "nix-\${{ runner.os }}-\${{ hashFiles('flake.lock', 'dev/flake.lock', 'lock/flake.lock') }}";
                restore-keys = "nix-\${{ runner.os }}-";
              };
            };
          }
          {
            github-actions = {
              name = "Restore Nix fetches and evaluations";
              "if" = "inputs.nixCache == 'true' && inputs.saveNixCache != 'true'";
              uses = "actions/cache/restore@55cc8345863c7cc4c66a329aec7e433d2d1c52a9";
              "with" = {
                path = "~/.cache/nix";
                key = "nix-\${{ runner.os }}-\${{ hashFiles('flake.lock', 'dev/flake.lock', 'lock/flake.lock') }}";
                restore-keys = "nix-\${{ runner.os }}-";
              };
            };
          }
        ];
    };

    pipelines = {
      ci = {
        github-actions = {
          settings.name = "CI";
          pathTriggers.enable = lib.mkForce false;
        };

        jobSets.nix = {
          tags = [ "nix" ];
          jobDefaults.steps = [ (nixSetup { }) ];
        };

        jobs = {
          pre-commit = {
            steps = [ (nixSetup { nixCache = false; }) ];
            profile = "pre-commit";
            github-actions.name = "Pre-commit";
            github-actions.env.GITHUB_EVENT_BEFORE = "\${{ github.event.before }}";
            branches.default.triggers.onMergeRequest = true;
            commands = [ "pre-commit-ci" ];
          };

          build = {
            tags = [ "nix" ];
            github-actions.name = "Build";
            branches.default.triggers = {
              onPush = true;
              onMergeRequest = true;
            };
            commands = [
              ''
                out=$(nix eval --raw .#packages.x86_64-linux.default.outPath)
                if nix path-info --option narinfo-cache-negative-ttl 0 --store ${cacheStore} "$out" >/dev/null 2>&1; then
                  echo "cached: $out"
                  exit 0
                fi
                nix build --print-build-logs --show-trace .#packages.x86_64-linux.default
              ''
            ];
          };
        }
        // lib.listToAttrs (
          map (
            name:
            lib.nameValuePair "check-${name}" {
              tags = [ "nix" ];
              github-actions.name = "Check ${name}";
              branches.default.triggers = {
                onPush = true;
                onMergeRequest = true;
              };
              commands = [
                ''
                  out=$(nix eval --raw .#checks.x86_64-linux.${name}.outPath)
                  if nix path-info --option narinfo-cache-negative-ttl 0 --store ${cacheStore} "$out" >/dev/null 2>&1; then
                    echo "cached: $out"
                    exit 0
                  fi
                  nix build --print-build-logs --show-trace .#checks.x86_64-linux.${name}
                ''
              ];
            }
          ) checkNames
        );
      };

      profiles.github-actions = {
        settings.name = "CI profiles";
        pathTriggers.extraPaths = [
          "dev/profile-registry.json"
          "flake.lock"
          "dev/flake.lock"
          "lock/flake.lock"
        ];
      };
    };
  };
}
