[← README](../README.md) · [Chart types](chart-types.md) · [API](api.md) · [Performance](performance.md) · [Building](building.md) · [Known gaps](known-gaps.md) · [Scope](scope.md) · [Roadmap](roadmap.md)

# Building

## Choose a package

All three packages use [OxCaml](https://oxcaml.org). Install them from a
checkout of this repository. They are not published.

| Package | What you get |
|---|---|
| `tradecaml` | All headless libraries and the `Tradecaml` umbrella. Link just `tradecaml.lob` for the matching engine. No browser toolchain is needed. |
| `tradecaml-web` | The `Tradecaml_web` browser library and a JS bundle under `share/tradecaml-web/tradecaml.js`. |
| `tradecaml-bonsai` | The `Tradecaml_bonsai` chart component, built on `tradecaml-web`. |

### Create the switch

Start with an initialised opam 2.6.1 and run these commands from the repository
root. The two repository snapshots match CI. They contain the 5.2 OxCaml
compiler, its js_of_ocaml patches and a compatible Jane Street preview.

```sh
ox=git+https://github.com/oxcaml/opam-repository.git#afddc8337950dbc02863fe30ae58735a1cf2719f
base=git+https://github.com/ocaml/opam-repository.git#d84cf31c7dc731a040a072ad455a629ac0909e30
opam repository add --dont-select tradecaml-ox "$ox"
opam repository add --dont-select tradecaml-base "$base"
ac_cv_func_pipe2=no opam switch create ./.oxcaml \
  --packages=ocaml-variants.5.2.0+ox,oxcaml-compiler.5.2.0minus39 \
  --repos=tradecaml-ox,tradecaml-base
eval "$(opam env --switch=./.oxcaml --set-switch)"
```

### Install from source

Choose one command for a native or browser project. The explicit opam
filenames keep opam from selecting every package in the checkout.

```sh
opam install ./tradecaml.opam
opam install ./tradecaml.opam ./tradecaml-web.opam
```

For Bonsai, pin the patched CSS preprocessor first. The version is required
because `bonsai_web` depends on that exact preview.

```sh
opam pin add -yn --kind=path ppx_css.v0.18~preview.130.106+341 .oxcaml/vendor/ppx_css
opam install ./tradecaml.opam ./tradecaml-web.opam ./tradecaml-bonsai.opam
```

## Develop in this checkout

For a headless build, install only Dune in the OxCaml switch and restrict
the install target to the native package.

```sh
opam install dune.3.24.2
scripts/build.sh --only-packages tradecaml @install
```

For the full suite, install Node.js (CI uses Node 24) and the system
dependencies. On macOS use `brew install gmp pkgconf libffi openssl@3 zlib`.
The dependency script includes the CSS pin. Run it in the switch selected
above. The build scripts also accept a named switch or local switch path
in `TRADECAML_SWITCH`, or an environment selected by opam.

```sh
OPAMJOBS=4 OPAMSOLVERTIMEOUT=900 scripts/ci-deps.sh
TRADECAML_BONSAI=1 scripts/build.sh @all  # release, including the Bonsai example
scripts/build.sh @runtest @js             # examples, native tests and Node checks
scripts/build.sh @opam                    # regenerate after editing dune-project
scripts/bundle.sh                         # dist/tradecaml.js, runtime guard, 75 KiB gzip limit
```

To view the demo:

```sh
scripts/build.sh @demo
python3 -m http.server 8765 --directory _build/default   # demo at /demo/index.html
```

Demo URL params: `style` (any style name, e.g. `footprint`, `kagi`), `ind` (comma-separated:
`sma20,ema50,bb20,vwap,rsi14,macd,vp`; empty for none), `interval` (`1m`…`W`), `n`,
`renderer=webgpu|canvas`, `theme=dark|light`, `bench=1`.

**Cool builds.** `scripts/build.sh`, `scripts/bundle.sh` and `bonsai/build.sh` run
Dune with `taskpolicy -b` when available (macOS background priority) and
2 jobs, so builds are slower but the laptop stays cool. `JOBS=N` overrides the
job count. They also take a machine-wide lock, so checkouts never build at once
and nothing compiles during `scripts/bench.sh <name>`, and from a git worktree
they fall back to the main checkout's switch ([`scripts/env.sh`](../scripts/env.sh)). For opam installs, use `OPAMJOBS=1 taskpolicy -b opam install ...`.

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
