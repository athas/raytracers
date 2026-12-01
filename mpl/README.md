# MPL implementation

Written for [MaPLe (MPL)](https://github.com/MPLLang/mpl), a
parallelism-oriented fork of MLton.  This is the same program as
`examples/src/ray` in the MPL repository.

Build with `make ray`.  The program takes the following options, all
of which are optional:

* `-m height`
* `-n width`
* `-f file.ppm`
* `-s <rgbbox|irreg>`
* `-grain n` (granularity of the parallel rendering loop)

The number of processors is passed to the MPL runtime, e.g.:

```
$ ./ray @mpl procs 8 -- -s irreg -f irreg.ppm
```

`make` renders both scenes using all processors (set `PROCS` to
change this).
