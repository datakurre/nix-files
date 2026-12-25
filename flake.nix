{
  nixConfig = {
    extra-substituters = [ "https://cache.numtide.com" ];
    extra-trusted-public-keys = [
      "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g="
    ];
  };

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    nixpkgs-unstable.url = "github:NixOS/nixpkgs/nixos-26.11";
#   nixpkgs-unstable.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-compat.url = "github:edolstra/flake-compat";
    flake-compat.flake = false;
    home-manager.url = "github:nix-community/home-manager/release-26.11";
    home-manager.inputs.nixpkgs.follows = "nixpkgs";
    nixgl.url = "github:nix-community/nixGL";
    nix-vscode-extensions.url = "github:nix-community/nix-vscode-extensions";
    agent-sandbox.url = "github:datakurre/agent-sandbox";
    bpmn-to-image.url = "github:datakurre/bpmn-to-image";
    bpmn-to-image.inputs.nixpkgs.follows = "nixpkgs";
    operaton-bpmn-modeler.url = "github:datakurre/bpmn-modeler";
    outline-editor.url = "github:datakurre/outline";
    outline-editor.inputs.nixpkgs.follows = "nixpkgs";
  };
  outputs =
    {
      self,
      nixpkgs,
      nixpkgs-unstable,
      home-manager,
      nixgl,
      ...
    }@inputs:
    let
      system = "x86_64-linux";

      unstableOverlay = final: prev: {
        unstable = import nixpkgs-unstable {
          system = prev.stdenv.hostPlatform.system;
          config = prev.config;
        };
      };

      swaylockXjackOverlay = final: prev: {
        swaylock = prev.swaylock.overrideAttrs (old: {
          patches = (old.patches or [ ]) ++ [
            ./pkgs/swaylock-xjack/patches/0001-add-effect-api.patch
            ./pkgs/swaylock-xjack/patches/0002-add-xjack-effect.patch
            ./pkgs/swaylock-xjack/patches/0003-add-xjack-cli-options.patch
            ./pkgs/swaylock-xjack/patches/0004-incremental-render.patch
            ./pkgs/swaylock-xjack/patches/0005-custom-source-text.patch
            ./pkgs/swaylock-xjack/patches/0006-weighted-word-slots.patch
            ./pkgs/swaylock-xjack/patches/0007-restart-on-scroll.patch
            ./pkgs/swaylock-xjack/patches/0008-performance-fixes.patch
          ];
        });
      };

      bpmnModelerOverlay = final: prev: {
        bpmn-modeler = prev.writeShellScriptBin "bpmn-modeler" ''
          exec ${
            inputs.operaton-bpmn-modeler.packages.${prev.stdenv.hostPlatform.system}.default
          }/bin/operaton-modeler "$@"
        '';
      };

      agentSandboxOverlay = final: prev: {
        agent-sandbox = prev.symlinkJoin {
          name = "agent-sandbox";
          paths = [ inputs.agent-sandbox.packages.${prev.stdenv.hostPlatform.system}.default ];
          nativeBuildInputs = [ prev.makeWrapper ];
          postBuild = ''
            wrapProgram $out/bin/agent-sandbox --add-flags "--nix --git --ssh --gpg --devenv --ports --mounts --proxy --workspace"
          '';
        };
      };

      pkgs = import nixpkgs {
        inherit system;
        overlays = [
          inputs.nix-vscode-extensions.overlays.default
          inputs.bpmn-to-image.overlays.default
          unstableOverlay
          agentSandboxOverlay
          bpmnModelerOverlay
        ];
      };

      mkNixos =
        host:
        {
          name,
          description,
          home,
          homeStateVersion,
        }:
        nixpkgs.lib.nixosSystem {
          inherit system;
          modules = [
            (
              { ... }:
              {
                nixpkgs.overlays = [
                  inputs.nix-vscode-extensions.overlays.default
                  inputs.bpmn-to-image.overlays.default
                  self.overlays.default
                  swaylockXjackOverlay
                  agentSandboxOverlay
                  bpmnModelerOverlay
                ];
                user.name = name;
                user.description = description;
                user.home = home;
                home-manager.users.${name}.home.stateVersion = homeStateVersion;
                home-manager.extraSpecialArgs.outlineEditor = inputs.outline-editor;
              }
            )
            home-manager.nixosModules.home-manager
            host
            ./default-configuration.nix
          ];
        };
      mkHome =
        {
          username,
          homeDirectory,
          stateVersion,
        }:
        home-manager.lib.homeManagerConfiguration {
          pkgs = import nixpkgs {
            inherit system;
            config.allowUnfreePredicate =
              pkg:
              builtins.elem (nixpkgs.lib.getName pkg) [
                "corefonts"
                "discord"
                "vagrant"
              ];
            overlays = [
              inputs.nix-vscode-extensions.overlays.default
              inputs.bpmn-to-image.overlays.default
              unstableOverlay
              swaylockXjackOverlay
              agentSandboxOverlay
            ];
          };
          modules = [
            {
              home.username = username;
              home.homeDirectory = homeDirectory;
              home.stateVersion = stateVersion;
            }
            ./home-configuration.nix
          ];
          extraSpecialArgs = {
            inherit nixgl;
            operatonBpmnModeler = inputs.operaton-bpmn-modeler;
            outlineEditor = inputs.outline-editor;
          };
        };
    in
    {
      overlays.default = unstableOverlay;
      overlays.swaylock-xjack = swaylockXjackOverlay;
      overlays.agent-sandbox = agentSandboxOverlay;
      overlays.bpmn-to-image = inputs.bpmn-to-image.overlays.default;
      overlays.bpmn-modeler = bpmnModelerOverlay;

      formatter.${system} = pkgs.writeShellApplication {
        name = "formatter";
        runtimeInputs = [
          pkgs.treefmt
          pkgs.nixfmt
        ];
        text = ''
          treefmt "$@"
        '';
      };

      packages.${system}.bpmn-modeler = pkgs.bpmn-modeler;

      homeConfigurations."atsoukka" = mkHome {
        username = "atsoukka";
        homeDirectory = "/home/atsoukka";
        stateVersion = "24.11";
      };

      nixosConfigurations.albemuth = mkNixos ./machines/albemuth-x1g9 {
        name = "datakurre";
        description = "Asko Soukka";
        home = "/home/datakurre";
        homeStateVersion = "24.05";
      };

      nixosConfigurations.makondo = mkNixos ./machines/makondo-p7670 {
        name = "atsoukka";
        description = "Asko Soukka";
        home = "/home/atsoukka";
        homeStateVersion = "24.11";
      };
    };
}
