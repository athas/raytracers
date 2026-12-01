# OCaml implementation

Uses OCaml 5 with [domainslib](https://github.com/ocaml-multicore/domainslib) (0.5 or later).

## Requisites

```
opam install ocamlbuild ocamlfind domainslib
```

## Running

Just `make ray.native`. The generated `ray.native` takes the following options,
all of which are optional:

* `-m height`
* `-n width`
* `-f file.ppm`
* `-s <rgbbox|irreg>`
* `--cores number-of-cores`
* `--chunk-size-render chunk-size-of-pixels`
