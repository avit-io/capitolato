{
  description = "Capitolato: laws written once, as claims, and tried in the language of who has to keep them";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    # As sources, without evaluating their flakes. Bottega says whether a law makes sense; Sinopia is
    # what the translator for Emacs Lisp writes for; Ocra writes the site.
    bottega = { url = "github:avit-io/bottega"; flake = false; };
    sinopia = { url = "github:avit-io/sinopia"; flake = false; };
    ocra = { url = "github:avit-io/ocra"; flake = false; };
    # What the translator for Go writes for.
    rapid = { url = "github:flyingmutant/rapid/v1.2.0"; flake = false; };
  };

  outputs = { self, nixpkgs, bottega, sinopia, ocra, rapid }:
    let
      # ponytail: x86_64-linux only, like Sinopia; genAttrs over systems when needed.
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};

      # The site: sito/, a page a chapter, as Ocra writes a folder of Org.
      site = import "${ocra}/nix/libro.nix" pkgs { name = "capitolato"; src = ./sito; };

      # The languages of the translators, each with the framework it writes for.
      languages = [
        pkgs.emacs-nox
        pkgs.go
        (pkgs.haskellPackages.ghcWithPackages (p: [ p.aeson p.hedgehog ]))
      ];

      places = {
        BOTTEGA = "${bottega}";
        SINOPIA = "${sinopia}";
        RAPID = "${rapid}";
      };
    in
    {
      # The skill for who writes claims, or code against them: the folder of a SKILL.md. Another
      # repository takes it with github:avit-io/taccuino.
      lib.skills.capitolato = ./.agents/skills/capitolato;

      packages.${system} = {
        # nix run github:avit-io/capitolato -- scorta.capitolato > scorta.json
        default = pkgs.writeShellApplication {
          name = "capitolato";
          runtimeInputs = [ pkgs.emacs-nox ];
          runtimeEnv = { inherit (places) BOTTEGA; };
          text = ''exec ${pkgs.runtimeShell} ${./.}/bin/capitolato "$@"'';
        };

        # nix run github:avit-io/capitolato#elisp -- design.org my-laws my > test/my-laws.el
        elisp = pkgs.writeShellApplication {
          name = "capitolato-elisp";
          runtimeInputs = [ pkgs.emacs-nox ];
          runtimeEnv = { inherit (places) BOTTEGA; };
          text = ''exec ${pkgs.runtimeShell} ${./.}/bin/capitolato-elisp "$@"'';
        };

        # nix build .#site → https://avit-io.github.io/capitolato/
        inherit site;
      };

      checks.${system} = {
        inherit site;

        # make: the compilation without warnings, the tests, and every translator on the sample.
        tests = pkgs.runCommand "capitolato-tests" (places // { nativeBuildInputs = languages; }) ''
          export HOME=$TMPDIR LANG=C.UTF-8 GOFLAGS=-mod=mod GOPROXY=off GOTOOLCHAIN=local
          cp -r ${./.} src && chmod -R u+w src && cd src
          patchShebangs bin tools
          make
          touch $out
        '';

        # The program, as one finds it.
        program = pkgs.runCommand "capitolato-program" { nativeBuildInputs = [ self.packages.${system}.default ]; } ''
          export HOME=$TMPDIR
          cp ${./campione}/scorta.capitolato .
          capitolato scorta.capitolato | diff - ${./campione}/scorta.json
          touch $out
        '';
      };

      devShells.${system}.default = pkgs.mkShell (places // { packages = languages ++ [ pkgs.gnumake ]; });
    };
}
