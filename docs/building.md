[← README](../README.md) · [Chart types](chart-types.md) · [API](api.md) · [Performance](performance.md) · [Building](building.md) · [Known gaps](known-gaps.md) · [Scope](scope.md) · [Roadmap](roadmap.md)

# Building

The toolchain is [OxCaml](https://oxcaml.org), Jane Street's OCaml 5.2 branch.
It lives in a project-local switch under `.oxcaml/`, and the scripts select it
themselves. One-time setup:

```
cd .oxcaml
ac_cv_func_pipe2=no opam switch create . --packages=ocaml-variants.5.2.0+ox \
  --repos ox=git+https://github.com/oxcaml/opam-repository.git,default
eval $(opam env --switch=. --set-switch)
opam pin add -y --kind=path ppx_css vendor/ppx_css     # see "ppx_css" below
brew install gmp pkgconf libffi openssl@3 zlib         # Bonsai depexts
OPAMJOBS=4 OPAMSOLVERTIMEOUT=900 taskpolicy -b opam install dune js_of_ocaml \
  js_of_ocaml-compiler js_of_ocaml-ppx qcheck-core bonsai_web
cd ..
```

Then:

```
scripts/build.sh @demo                                    # cool build (see below)
python3 -m http.server 8765 --directory _build/default   # demo at /demo/index.html
scripts/bundle.sh                                         # dist/tradecaml.js + size guard
```

Demo URL params: `style` (any style name, e.g. `footprint`, `kagi`), `ind` (comma-separated:
`sma20,ema50,bb20,vwap,rsi14,macd,vp`; empty for none), `interval` (`1m`…`W`), `n`,
`renderer=webgpu|canvas`, `theme=dark|light`, `bench=1`.

**Cool builds.** `scripts/build.sh`, `scripts/bundle.sh` and `bonsai/build.sh` run
dune with `taskpolicy -b` (macOS background priority, efficiency cores only) and
2 jobs, so builds are slower but the laptop stays cool. `JOBS=N` overrides the
job count. They also take a machine-wide lock, so checkouts never build at once
and nothing compiles during `scripts/bench.sh <name>`, and from a git worktree
they use the main checkout's switch ([`scripts/env.sh`](../scripts/env.sh)). For opam installs, use `OPAMJOBS=1 taskpolicy -b opam install ...`.

**pipe2.** On a Mac whose Xcode SDK is newer than the running macOS (here SDK 27,
macOS 26.6), OCaml's configure enables `pipe2`. The OS doesn't have it, so the
weak symbol is null, and dune (parallel builds), ocamlbuild and topkg segfault.
Build the compiler with `ac_cv_func_pipe2=no` (as above). For an existing switch,
run `ac_cv_func_pipe2=no opam reinstall ocaml-variants` (`ocaml-compiler` on
upstream OCaml switches). Check with
`grep PIPE2 $(ocamlfind ocamlc -where)/caml/s.h`, which should print `#undef`.

**ppx_css.** `bonsai_web` v0.18~preview.130.106 fails to build under dune 3.24.
Its `css_inliner` derives module names from its argument, which dune now passes
as `./name.css`, so it emits `include ./name__generated`.
`.oxcaml/vendor/ppx_css` is the same release with one change: `Filename.basename`
at that spot.

**Real data for tests.** Tests run on synthetic data, offline. Some checks also
run against real market data when it's present, and skip otherwise:

```bash
scripts/fetch-data.sh              # list datasets and what's cached
scripts/fetch-data.sh itch-head    # first 64 MB of a Nasdaq ITCH 5.0 day (~2.3M messages)
scripts/fetch-data.sh itch-day     # the whole day, 3.5 GB compressed, resumable
```

Files go into `data/` (gitignored; `TRADECAML_DATA` points elsewhere) and are
fetched once. In tests, `Testdata.with_file` hands a check the file or prints a
`skip:` line naming the command that fetches it. The suite doesn't depend on
any data source: these are only for checking decoders against real input and
for benchmarks. The ITCH samples are Nasdaq's public ones, used for testing
here and not redistributed.
