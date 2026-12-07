# HLOGO

HLOGO is a Logo-style turtle-graphics DSL in Haskell where drawing behavior is controlled by effect handlers. Rather than hard-coding control flow into drawing commands, handlers define and compose effects such as state, randomness, nondeterministic branching, exceptions, and coroutine scheduling. The examples show how this makes complex drawing programs—backtracking trees, replayed paths, interleaved coroutines, and communicating cellular automata—easier to express. Drawings can be previewed live in the browser or exported as PNGs.

## Quick start

Requires [Stack](https://docs.haskellstack.org/) and GHC 9.8.4. The project is configured to use the system GHC; Stack will not install a compiler automatically.

```sh
stack build
stack run -- list
```

### Live preview in the browser

First start the drawing program:

```sh
stack run -- spiral 20
```

Then serve the static page from another terminal:

```sh
python3 -m http.server 8000
```

Open <http://localhost:8000>; drawing starts playing once the browser connects. Programs draw immediately by default; the `20` in the example command means a 20 ms delay between segments. Press `Ctrl+C` to stop the drawing program when done.

Common commands:

```sh
stack run --                 # runs `test` by default, drawing immediately
stack run -- tree            # runs `tree`
stack run -- tree 20         # 20 ms delay between segments
stack run -- tree -hd        # hide the turtle cursor (also `--hide-cursor`)
stack run -- list            # list all examples
```

### Exporting static images

The Makefile renders examples to `output/<example>.png`, also saving the drawing data as `.txt`:

```sh
make tree
make mesh SIZE=100 ZOOM=8
```

`SIZE` is the canvas side length (must be even, default 800); `ZOOM` is the integer zoom factor (default 1). Offline rendering requires Python 3 and Matplotlib. Run `make` to see the available targets, and `make clean` to remove generated images and data files.

## Examples

| Example | Preview |
| --- | --- |
| `tree`: recursive branching | ![tree example](assets/tree.png) |
| `automata`: cellular automaton | ![automata example](assets/automata.png) |
| `trails`: ant trails | ![trails example](assets/trails.png) |
| `mesh`: coroutine-interleaved drawing | ![mesh example](assets/mesh.png) |

Run `stack run -- list` for more examples; the source of each one lives in [`src/HLOGO/Examples/`](src/HLOGO/Examples/).
