MPL ?= mpl
MPLFLAGS ?= -default-type int64 -default-type word64

# Number of processors used by the MPL runtime.
PROCS ?= $(shell getconf _NPROCESSORS_ONLN)

all: rgbbox_1000.ppm irreg_1000.ppm

ray: ray.mlb *.sml
	$(MPL) $(MPLFLAGS) -output $@ ray.mlb

rgbbox_1000.ppm: ray
	./ray @mpl procs $(PROCS) -- -f $@ -s rgbbox -n 1000 -m 1000

irreg_1000.ppm: ray
	./ray @mpl procs $(PROCS) -- -f $@ -s irreg -n 1000 -m 1000

.PHONY: clean

clean:
	rm -f ray *.ppm
