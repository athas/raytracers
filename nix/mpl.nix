# MaPLe (MPL), built from source. Bootstraps with the MLton from nixpkgs, in the
# same manner as the nixpkgs MLton derivation. The compile-time C compiler and
# GMP paths are recorded in the installed 'mpl' driver, so programs can be
# compiled without them being in the environment.
{ lib, stdenv, gmp, mlton, which, src, version }:

stdenv.mkDerivation {
  pname = "mpl";
  inherit version src;

  nativeBuildInputs = [ mlton which ];
  buildInputs = [ gmp ];
  strictDeps = true;

  # Same as for MLton in nixpkgs.
  enableParallelBuilding = false;

  preBuild = ''
    patchShebangs .

    makeFlagsArray=(
      MLTON_VERSION="${version}"
      CC="$(type -p cc)"
      PREFIX="$out"
      WITH_GMP_INC_DIR="${lib.getDev gmp}/include"
      WITH_GMP_LIB_DIR="${lib.getLib gmp}/lib"
    )
  '';

  meta = {
    description = "Parallel functional programming compiler for Standard ML, based on MLton";
    homepage = "https://github.com/MPLLang/mpl";
    license = lib.licenses.hpnd;
    platforms = mlton.meta.platforms;
    mainProgram = "mpl";
  };
}
