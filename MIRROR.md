# About this mirror

This repository is an unofficial mirror of the artifact of a POPL 2020 paper:

> Gilles Barthe, Sandrine Blazy, Benjamin Grégoire, Rémi Hutin, Vincent Laporte,
> David Pichardie and Alix Trieu. *Formal Verification of a Constant-Time
> Preserving C Compiler*. Proc. ACM Program. Lang. 4, POPL (2020).
> <https://doi.org/10.1145/3371075>

The authors did not make this copy and do not maintain it. The original is
[on the ACM's site](https://dl.acm.org/do/10.1145/3373097/full/popl20main-p31-p-3371075-artifact-accepted-archive.zip).

The first commit is the archive's `compcert-ct-preserv` folder, unmodified. The
archive is `popl20main-p31-p-3371075-artifact-accepted-archive.zip`, with SHA-256
`8b06490c566bd52ab3665830c9229b0786379617df7244b0ef3bed78d619ec14`. Later commits
add only this file, `flake.nix` and `flake.lock`.

The branch `per-call-inlining` is not the authors' work either. It lets the inliner
decide call by call, from a table given with `-finline-table`. It names each call
by its line and column in the preprocessed text. All proofs are checked again;
`backend/Inliningproof.v` is unchanged.

With `-fstubs`, the compiler reads only the functions that have an entry in the
table and those that are to be inlined into them. Every other function in the
file becomes a declaration before parsing (`driver/Stubs.ml`), as if it were in
another file. The proved passes start from the program that is left, so their
theorems are about that program. The step itself is not proved, like the parser;
`-dstubs` writes the text that it leaves.

## License

This is not free software. It comes under the INRIA Non-Commercial License
Agreement in [LICENSE](LICENSE), which allows educational, research, personal and
evaluation use only. This mirror passes on the same terms and grants no others.
Some files are also under the GNU GPL; `LICENSE` lists them.

## Building with Nix

    nix build github:windtf/compcert-ct
    ./result/bin/ccomp test/example.c -o example

The build checks every Coq proof, extracts the compiler and compiles the authors'
cryptographic programs. It needs an x86-64 Linux machine. `nix develop` opens a
shell with the same versions of Coq, OCaml and Menhir.

CompCert-CT refuses some C that CompCert accepts, among it `switch` statements
and assignments of whole structs. The `clightgen` tool does not compile in this
artifact, so the package leaves it out.
