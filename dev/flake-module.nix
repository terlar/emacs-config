{ inputs, ... }:

{
  imports = [
    inputs.dev-flake.flakeModule
    inputs.first-ci-kit.flakeModules.default
    inputs.first-ci-kit.flakeModules.git-hooks
    ./ci.nix
    ./test-home-configuration.nix
  ];

  dev.name = "terlar/emacs-config";

  perSystem =
    {
      config,
      pkgs,
      ...
    }:
    {
      treefmt = {
        settings.formatter.nixfmt.excludes = [ "lock/**/*.nix" ];
      };

      # Generator hook needs nix, unavailable in the flake check sandbox.
      pre-commit.check.enable = false;

      pre-commit.settings.hooks = {
        conform.enable = true;
        statix.settings.ignore = [ "lock" ];
        first-ci-kit-gen-github-actions = {
          enable = true;
          files = "^(dev/ci\\.nix|dev/flake\\.lock)$";
        };
        first-ci-kit-profile-registry = {
          enable = true;
          files = "^(flake\\.(nix|lock)|dev/.*)$";
        };
      };

      devshells.default = {
        commands = [
          { package = pkgs.gdb; }
          {
            name = "test-emacs-config";
            help = "launch bundled Emacs with configuration from source";
            category = "emacs";
            command = ''
              exec nix run $PRJ_ROOT
            '';
          }
          {
            package = config.packages.reloadEmacsConfig;
            help = "reload and launch Emacs service";
            category = "emacs";
          }
          {
            package = config.packages.updateCaches;
            help = "update Nix caches";
            category = "nix";
          }
          {
            name = "update-screenshots";
            help = "generate new screenshots";
            category = "emacs";
            command = ''
              exec nix run $PRJ_ROOT#updateScreenshots
            '';
          }
        ];
      };

      packages = {
        pre-commit-ci = pkgs.callPackage ./packages/pre-commit-ci/package.nix {
          pre-commit = config.pre-commit.settings.package;
          pre-commit-config = config.pre-commit.settings.configFile;
        };

        default = pkgs.writeShellApplication {
          name = "test-emacs-config";
          runtimeInputs = [
            config.packages.emacs-env
            pkgs.lndir
          ];
          text = ''
            XDG_DATA_DIRS="$XDG_DATA_DIRS:${
              builtins.concatStringsSep ":" (map (x: "${x}/share") config.packages.emacs-config.runtimeInputs)
            }"
            EMACS_DIR="$(mktemp -td emacs.XXXXXXXXXX)"
            lndir -silent ${config.packages.emacs-config} "$EMACS_DIR"
            emacs --init-directory "$EMACS_DIR" "$@"
          '';
        };

        reloadEmacsConfig = pkgs.writeShellApplication {
          name = "reload-emacs-config";
          text = ''
            systemctl --user restart emacs.service
            while ! emacsclient -a false -e t 2>/dev/null
            do sleep 1; done
            emacsclient -nc
          '';
        };

        updateCaches = pkgs.writeShellApplication {
          name = "update-caches";
          runtimeInputs = [ pkgs.cachix ];
          text = ''
            cachix use -O . nix-community
            cachix use -O . terlar
          '';
        };

        updateScreenshots = pkgs.writeShellApplication {
          name = "update-screenshots";
          runtimeInputs = [
            pkgs.lndir
            config.packages.emacs-env
          ];
          text = ''
            EMACS_DIR="$(mktemp -td emacs.XXXXXXXXXX)"
            lndir -silent ${config.packages.emacs-config} "$EMACS_DIR"
            emacs --fullscreen --init-directory "$EMACS_DIR" --load ${./screenshots.el} --eval '(kill-emacs)'
          '';
        };
      };

      checks = {
        build-config = config.packages.emacs-config;
        build-env = config.packages.emacs-env;
        build-config-pgtk = config.packages.emacs-config-pgtk;
        build-env-pgtk = config.packages.emacs-env-pgtk;
      };
    };
}
