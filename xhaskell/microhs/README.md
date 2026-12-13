# MicroHs kernel

`xhaskell-mhs` is the MicroHs-backed kernel. It is available in native
JupyterLab and in JupyterLite, where it is displayed as
**Haskell (MicroHs `<version>`)**.

## Build

For native JupyterLab:

```sh
pixi run -e native native
pixi run -e native serve
```

For JupyterLite:

```sh
pixi run -e wasm-build wasm
pixi run -e wasm-build serve
```

`cmake/MicroHs.cmake` downloads the pinned MicroHs release and builds the REPL
runtime. Build products remain in the top-level `build/` and `wasm-build/`
directories.

## Runtime

The kernel holds a persistent `ReplCtx`, so successful declarations remain
available to later cells. It supports expressions, IO, declaration prefixes
followed by executable code, completion, inspection, completeness checks, and
rich display output. Startup evaluates a small internal expression to warm the
compiler before accepting user cells.

`XHaskell.Display` emits HTML, LaTeX, and Markdown as Jupyter `display_data`.
Plain values remain `execute_result`, and normal output remains stream output.
Language compatibility follows MicroHs rather than full GHC/GHCi.

## Layout

- `browser/`: Emscripten environment setup and module paths.
- `haskell/`: REPL implementation and display module.
- `include/`, `src/`: C++ interfaces, interpreter, and entry points.
- `share/`: kernelspec and installed data.
- `licenses/`: generated runtime notices; distribution provenance is in `../../licenses.toml`.

The native and Wasm builds embed the precompiled `generated/base.pkg` shipped with MicroHs
using `--embed-packages`. Each REPL loads it with `loadEmbedded` at startup.
JupyterLite only needs to mount the project display module under
`/usr/lib/haskell-packages/microhs`.

## Licenses and tests

Both variants are built without GMP. MicroHs uses its non-GMP runtime, so no
GMP header, library, or GMP corresponding-source archive is required for this
backend. The installed `SOURCE_OFFER.md` still identifies the complete
distribution-level source bundle, including the separate GHC runtime inputs.

Coverage is shared across `test/cpp/microhs/`, `test/python/`, and
`test/browser/`.

### Loading a custom package database

Use MicroHs 0.17.11.0 to build packages for this kernel. For example, from
a directory containing a module named Example.hs, run

```sh
mhs -Pexample-1.0 Example -o example.pkg
mhs -Q example.pkg "$PWD/db"
export MHS_PACKAGE_PATH="$PWD/db"
```

Start the native kernel with that environment and evaluate `import Example`.
The search path accepts colon-separated database roots, each containing
module index files and a `packages/` subdirectory. Keep unpacked source
modules on `MHS_LIBRARY_PATH`.

For JupyterLite, mount the entire database at the browser default path
when building the site.

```sh
jupyter lite build --XeusAddon.mounts="$PWD/db:/usr/lib/microhs/packages-db"
```

Include transitive dependencies. Packages relying on unavailable native
FFI symbols cannot run in the browser.
