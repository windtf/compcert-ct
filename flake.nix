{
  description = "CompCert-CT: a CompCert 3.4 proved to preserve constant-time security (POPL 2020)";

  # The end of nixos-19.09, the last nixpkgs release with both the Coq (8.8.2)
  # and the Menhir (20181113) that README.md asks for. It is not itself a flake.
  inputs.nixpkgs = {
    url = "github:NixOS/nixpkgs/75f4ba05c63be3f147bcc2f7bd4ba1f029cedcb1";
    flake = false;
  };

  outputs = { self, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs {
        inherit system;
        overlays = [ ];
        # The license allows non-commercial use only, so nixpkgs calls it unfree.
        config.allowUnfree = true;
      };

      coq = pkgs.coq_8_8;
      # OCaml 4.07.1, which README.md recommends. It only compiles the extracted
      # code, so it need not be the OCaml that Coq itself was built with.
      ocamlPackages = pkgs.ocaml-ng.ocamlPackages_4_07;
    in
    {
      packages.${system}.default = pkgs.stdenv.mkDerivation {
        pname = "compcert-ct";
        version = "3.4";
        src = self;

        nativeBuildInputs = [
          coq
          ocamlPackages.ocaml
          ocamlPackages.findlib
          ocamlPackages.menhir
        ];

        enableParallelBuilding = true;

        # ccomp calls gcc to preprocess, assemble and link, so -toolprefix gives
        # it a fixed one. nixpkgs' gcc may define _FORTIFY_SOURCE, which glibc's
        # headers warn about when, as here, the preprocessor runs without -O.
        configurePhase = ''
          runHook preConfigure
          ./configure -prefix $out -toolprefix ${pkgs.stdenv.cc}/bin/ \
            -install-coqdev \
            -coqdevdir $out/lib/coq/${coq.coq-version}/user-contrib/compcert \
            ${system}
          echo 'CPREPRO_OPTIONS += -U_FORTIFY_SOURCE' >> Makefile.config
          runHook postConfigure
        '';

        # "make install" copies this file, but "make all" builds it only for
        # clightgen, which the artifact's changes to CompCert broke.
        postBuild = "make exportclight/Clightdefs.vo";

        # Compile the authors' cryptographic programs with the new compiler.
        doCheck = true;
        checkPhase = ''
          runHook preCheck
          make -C test/crypto
          runHook postCheck
        '';

        meta = {
          description = "CompCert 3.4, modified and proved to preserve constant-time security";
          homepage = "https://doi.org/10.1145/3371075";
          license = pkgs.lib.licenses.inria-compcert;
          platforms = [ system ];
        };
      };
    };
}
