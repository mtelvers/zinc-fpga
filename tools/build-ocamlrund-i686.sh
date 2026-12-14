#!/bin/bash
# Build the reference runtime: OCaml 5.5.2's ocamlrund for 32-bit x86, static.
#
# The ZINC core is a 32-bit OCaml machine, so its reference must be too: a
# 64-bit ocamlrund reports Sys.word_size = 64, int_size = 63 and so on, and
# the standard library stores values derived from them. The binary is static
# so that it runs inside the day10 container, which has no 32-bit libc.
#
# Needs gcc-multilib. Output: tools/i686/ocamlrund (and ocamlrun).

set -euo pipefail

version=5.5.2
here=$(cd "$(dirname "$0")" && pwd)
src=${SRC:-$HOME/opt/src/ocaml-$version-i686}

if [ ! -d "$src" ]; then
  git clone -q --depth 1 --branch "$version" https://github.com/ocaml/ocaml.git "$src"
fi
cd "$src"

./configure --host=i686-pc-linux-gnu CC="gcc -m32" AS="as --32" ASPP="gcc -m32 -c" \
  PARTIALLD="ld -r -melf_i386" LDFLAGS="-static" \
  --disable-native-compiler --disable-ocamldoc --disable-ocamltest \
  --disable-debugger --without-zstd > configure.out

# glibc 2.39's 32-bit static libm exports fmod only as a compat symbol, which a
# static link can't use; the implementation, __ieee754_fmod, is exported.
cat > fmod_shim.c <<'C'
double __ieee754_fmod(double, double);
double fmod(double x, double y) { return __ieee754_fmod(x, y); }
C
gcc -m32 -O2 -c fmod_shim.c -o fmod_shim.o
sed -i "s|^BYTECCLIBS=|BYTECCLIBS= $PWD/fmod_shim.o |" Makefile.config

# ZINC's own I/O primitives (tools/zinc_io.c), for test programs that use
# them; the primitive table is generated from the runtime's sources.
cp "$here/zinc_io.c" runtime/zinc_io.c
grep -q zinc_io Makefile || sed -i 's/^  zstd$/  zstd \\\n  zinc_io/' Makefile

make -j"$(nproc)" runtime/ocamlrun runtime/ocamlrund > make-runtime.out
mkdir -p "$here/i686"
cp runtime/ocamlrun runtime/ocamlrund "$here/i686/"
file "$here/i686/ocamlrund"
