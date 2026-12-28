# Your first trading screen

[Install tradecaml](https://github.com/jackoregankenny/tradecaml/blob/main/docs/building.md#install)
with the browser package, `tradecaml-web`. In the same terminal, from the top of
the tradecaml folder, run these commands to make your own copy.

```sh
cp -R starter ../my-screen
cd ../my-screen
dune build
open _build/default/index.html
```

On Linux, use `xdg-open _build/default/index.html` for the last line. You can also
open that file from your browser. You don’t need a server.

Click **Buy**. You now hold one share. Watch your profit change as the price moves.
Click **Sell** to go back to zero shares. All prices and trades are made up.

Edit [screen.ml](screen.ml) or [index.html](index.html), run `dune build` again
and reload the page. [Build it step by step](https://github.com/jackoregankenny/tradecaml/blob/main/docs/guides/first-screen.md).
