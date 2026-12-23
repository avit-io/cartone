{
  description = "Cartone: systems by wiring, and Kubernetes as the spolvero, in Emacs Lisp";

  inputs.sinopia.url = "github:avit-io/sinopia";
  inputs.nixpkgs.follows = "sinopia/nixpkgs";
  # Ocra, for the colours of the site: the one Sinopia has.
  inputs.ocra.follows = "sinopia/ocra";
  # Taccuino: the skills taken from others, written in .agents/skills and checked. It has no inputs.
  inputs.taccuino.url = "github:avit-io/taccuino";

  outputs = { self, nixpkgs, sinopia, ocra, taccuino }:
    let
      # shortcut: x86_64-linux only, like Sinopia; genAttrs over systems when needed.
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; overlays = [ self.overlays.default ]; };

      # The site: the book (libro/), a page a chapter, as Ocra writes a folder of Org. Nothing is
      # evaluated: the answers are in the files.
      site = import "${ocra}/nix/libro.nix" pkgs { name = "cartone"; src = ./libro; };

      # The skills for who works here, those of Sinopia: how code is written, and how it is changed.
      # nix run .#skills writes them in .agents/skills.
      skills = taccuino.lib.compose pkgs {
        root = ./.;
        from = { inherit (sinopia.lib.skills) good-parts law-first refactoring; };
      };

      version = "0.2.1";

      # The command. What follows its -- is never an option of Emacs, so it cannot load or evaluate.
      commandWith = emacs: pkgs.writeShellScriptBin "cartone" ''
        exec ${(pkgs.emacsPackagesFor emacs).withPackages (epkgs: [ epkgs.cartone ])}/bin/emacs --batch -Q \
          -l cartone-command -f cartone-command -- "$@"
      '';
      command = commandWith pkgs.emacs-nox;

      # An Emacs for the image: without native compilation, which brings a whole compiler along,
      # and without what a batch never asks for. It is built here: no cache has it.
      small = pkgs.emacs-nox.override {
        withNativeCompilation = false;
        withMailutils = false;
        withSystemd = false;
      };

      # The sidecar of Argo CD (argocd/): the command, and the plugin that calls it. No shell is
      # on its path, and no credential in it.
      image = pkgs.dockerTools.buildLayeredImage {
        name = "ghcr.io/avit-io/cartone";
        tag = version;
        contents = [ (commandWith small) ];
        extraCommands = ''
          mkdir -p home/argocd/cmp-server/config home/argocd/cmp-server/plugins tmp
          chmod 1777 tmp
          cp ${./argocd/plugin.yaml} home/argocd/cmp-server/config/plugin.yaml
        '';
        config = {
          User = "999";
          Env = [ "PATH=/bin" "HOME=/tmp" "LANG=C.UTF-8" ];
          Entrypoint = [ "/bin/cartone" ];
          Labels."org.opencontainers.image.source" = "https://github.com/avit-io/cartone";
        };
      };
    in
    {
      # Cartone as a package of every Emacs: (require 'cartone) and its modules.
      overlays.default = nixpkgs.lib.composeExtensions sinopia.overlays.default (final: prev: {
        emacsPackagesFor = emacs: (prev.emacsPackagesFor emacs).overrideScope (efinal: eprev: {
          cartone = efinal.trivialBuild {
            pname = "cartone";
            inherit version;
            src = ./lisp;
            packageRequires = [ efinal.sinopia ];
          };
        });
      });

      # The Emacs that has Cartone, for the pkgs of the caller.
      lib.emacs = pkgs:
        (pkgs.extend self.overlays.default).emacs-nox.pkgs.withPackages (epkgs: [ epkgs.cartone ]);

      packages.${system} = {
        default = pkgs.emacs-nox.pkgs.cartone;
        # nix build .#site → the book as a site (https://avit-io.github.io/cartone/)
        inherit site;
        # nix run .#command -- render DIR; nix build .#image → the sidecar of Argo CD
        inherit command image;
        # nix run .#skills → the skills of others, as flake.lock has them, in .agents/skills
        skills = skills.program;
      };

      checks.${system} = {
        inherit site;
        # The skills in the repository are those of flake.lock.
        skills = skills.check;
        # The command, called as Argo CD does: nobody's home, no locale, and what it is given is not Lisp.
        command = pkgs.runCommand "cartone-command" { } ''
          run() { env -i HOME=/nonexistent CARTONE_WALL=${./examples/gitops/wall.eld} ${command}/bin/cartone "$@"; }
          run render ${./examples/gitops/shop} > out.yaml
          grep -q 'image: registry.example/shop/web:1.4.2$' out.yaml
          grep -q 'logs.example/flow: application$' out.yaml
          if run render ${./examples/gitops/shop} env=staging > no.yaml 2> why; then exit 1; fi
          test ! -s no.yaml && grep -q 'Given, and not wanted: env' why
          if run --eval '(write-region "x" nil "ran")' 2> /dev/null; then exit 1; fi
          test ! -e ran
          cp out.yaml $out
        '';
        # No warning is let through; the laws as tests; the book is current.
        lisp = pkgs.runCommand "cartone-test-lisp"
          { nativeBuildInputs = [ (sinopia.lib.emacs pkgs) ]; } ''
          export HOME=$TMPDIR
          cp -r ${./lisp} lisp && cp -r ${./examples} examples && cp -r ${./test} test
          cp -r ${./libro} libro && cp -r ${./tools} tools
          chmod -R u+w .
          emacs --batch -Q -L lisp -L examples --eval '(setq byte-compile-error-on-warn t)' \
            -f batch-byte-compile lisp/*.el examples/*.el
          rm -f lisp/*.elc examples/*.elc
          emacs --batch -Q -L lisp -L examples -l test/cartone-test.el -f ert-run-tests-batch-and-exit
          touch $out
        '';
      };

      devShells.${system}.default = pkgs.mkShell { packages = [ (sinopia.lib.emacs pkgs) pkgs.gnumake ]; };

      formatter.${system} = pkgs.nixpkgs-fmt;
    };
}
