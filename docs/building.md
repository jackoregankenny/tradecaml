[← README](../README.md) · [Chart types](chart-types.md) · [API](api.md) · [Performance](performance.md) · [Building](building.md) · [Known gaps](known-gaps.md) · [Scope](scope.md) · [Roadmap](roadmap.md)

# Install

<a id="install"></a>

tradecaml isn’t on opam yet, so you install it from a copy of this repository. The first
time takes about half an hour, nearly all of it building the OxCaml compiler.

**1. Get the code.**

```sh
git clone https://github.com/jackoregankenny/tradecaml.git
cd tradecaml
```

**2. Build the compiler.** You need [opam](https://opam.ocaml.org) 2.6.1, OCaml’s package
manager. If you have never used it, run `opam init` first.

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

The long numbers pin the exact versions we test with.

The last line points your terminal at the new compiler. In a new terminal, run it again
with the full path to `.oxcaml`. That works from any folder, so your own project can live
somewhere else.

**3. Install what you need.** Pick one.

| You want | Run |
|---|---|
| Everything that isn’t drawn: order books, backtests, data | `opam install ./tradecaml.opam` |
| That, plus charts, tables and ladders for the browser | `opam install ./tradecaml.opam ./tradecaml-web.opam` |

**4. Use it in your project.** Name the pieces you want in your `dune` file. Take one, such
as `tradecaml.lob`, or `tradecaml` for all of them.

```lisp
(executable
 (name main)
 (libraries tradecaml.lob))
```

```ocaml
let book = Lob.create ()
```

If you took them all, write `open Tradecaml` at the top of your file. The four that only run
outside the browser are never part of the whole, so name them yourself: `tradecaml.itch`,
`tradecaml.fix`, `tradecaml.cores` and `tradecaml.handoff`.

**For a web page, start [here](../src/web/README.md).**

### With Bonsai

[Bonsai](../bonsai/README.md) is Jane Street’s way of building web pages in OCaml. One of
the packages it needs has to be patched first:

```sh
opam pin add -yn --kind=path ppx_css.v0.18~preview.130.106+341 .oxcaml/vendor/ppx_css
opam install ./tradecaml.opam ./tradecaml-web.opam ./tradecaml-bonsai.opam
```

# Work on tradecaml itself

Install the tools the full test suite needs. You also need Node.js (we use version 24). On a
Mac, run `brew install gmp pkgconf libffi openssl@3 zlib` first.

```sh
OPAMJOBS=4 OPAMSOLVERTIMEOUT=900 scripts/ci-deps.sh
```

Then use these. Always build with the scripts, never with `dune` directly.

| To do this | Run |
|---|---|
| Build everything and run every test | `scripts/build.sh @default @runtest @js @demo` |
| Build only the parts that don’t need a browser | `scripts/build.sh --only-packages tradecaml @install` |
| Build everything, with the Bonsai example | `TRADECAML_BONSAI=1 scripts/build.sh @all` |
| Time something | `scripts/bench.sh lob_bench`, or any name in [`bench/`](../bench) |
| Make the JavaScript file, `dist/tradecaml.js` | `scripts/bundle.sh` |
| Update the opam files after editing `dune-project` | `scripts/build.sh @opam` |

The scripts take turns. If another copy of the repository is building, yours waits, so that
nothing disturbs a timing. They use two cores and run quietly. For more cores, set `JOBS`,
as in `JOBS=8 scripts/build.sh @default`.

## See the demos

```sh
scripts/build.sh @demo
python3 -m http.server 8765 --directory _build/default/demo
```

Then open one of these:

- <http://localhost:8765/terminal.html>, a trading terminal
- <http://localhost:8765/hindsight.html>, every order you could have placed
- <http://localhost:8765/blind.html>, backtests that can’t cheat
- <http://localhost:8765/gallery.html>, kinds of chart, with live Bitcoin prices
- <http://localhost:8765/index.html>, one chart with a million bars

You can set up that last one from its address, as in `index.html?style=kagi&n=100000`:

| Add | To choose |
|---|---|
| `style=footprint` | The [kind of chart](chart-types.md) |
| `ind=sma20,rsi14` | Indicators, from `sma20`, `ema50`, `bb20`, `vwap`, `rsi14`, `macd` and `vp`. Leave it empty for none |
| `interval=5m` | How much time each bar covers, from `1m` to `W` |
| `n=100000` | How many bars |
| `renderer=canvas` | Ordinary canvas, or `webgpu` for the graphics card |
| `theme=light` | `light` or `dark` |

## Test with real market data

The tests make up their own data and need no internet. A few can also use real data, and
skip that part if you don’t have it. To fetch some:

```sh
scripts/fetch-data.sh              # what there is, and what you have
scripts/fetch-data.sh itch-head    # the start of a Nasdaq day, 64 MB
scripts/fetch-data.sh itch-day     # the whole day, 3.5 GB. You can stop and carry on later
```

It goes in `data/`, which git ignores. Set `TRADECAML_DATA` to keep it somewhere else. These
are Nasdaq’s own public samples. We use them for testing and don’t pass them on.

## If something goes wrong

**Builds crash on a Mac.** If your Xcode is newer than your macOS, OCaml can be built to use
a system call, `pipe2`, that your Mac doesn’t have. Then `dune` crashes. The install steps
above avoid that with `ac_cv_func_pipe2=no`. To fix a compiler you already have, run
`ac_cv_func_pipe2=no opam reinstall ocaml-variants`. To check, run
`grep PIPE2 $(ocamlfind ocamlc -where)/caml/s.h`. It should print `#undef`.

**Bonsai won’t build.** The version of `ppx_css` it needs doesn’t work with our version of
`dune`, which gives it file names starting with `./`. The copy in `.oxcaml/vendor/ppx_css`
has a one-line fix. The install steps above use it.
