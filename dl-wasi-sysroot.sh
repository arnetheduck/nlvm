#!/bin/bash

set -e

MAJ="35"
MIN="0"
SYSROOT=wasi-sysroot-$MAJ.$MIN+m
SDK=wasi-sdk-$MAJ.$MIN-x86_64-windows # tar without symlinks!

# binaries must match at least the major llvm.version
LLVM_MAJ="$(cat llvm/llvm.version | cut -f1 -d.)"

mkdir -p ext
cd ext

[ -f $SDK/VERSION ] || {
  [ -f $SDK.tar.gz ] || {
    wget https://github.com/WebAssembly/wasi-sdk/releases/download/wasi-sdk-$MAJ/$SDK.tar.gz
  }

  tar xf $SDK.tar.gz
}
[ -d $SDK/lib/clang/$LLVM_MAJ ] || { echo "LLVM version mismatch"; exit 1 ; }

# Shape of the wasi-sdk distribution (contrast with llvm-mingw):
#
#   include/  lib/         <- tooling only (libxml2, cmake, pkgconfig, ...) -
#                            NOT the sysroot; it is NOT at the top level
#   share/wasi-sysroot/
#     include/             <- common headers sit directly here
#       c++/               <- libc++ headers
#       wasm32-wasip1/     <- per-target dirs hold only target-specific headers:
#       wasm32-wasip1-threads/   eh/ (libunwind), wasi/version.h
#       wasm32-wasip2/
#       wasm32-wasip3/
#       wasm32-webp2/
#     lib/<target>/        <- per-target libs, flat, plus eh/ and noeh/ subdirs
#                            for the two C++ runtime variants wasi-sdk ships
#   lib/clang/23/lib/
#     wasm32-unknown-wasip1/  <- clang resource dirs keyed by FULL TARGET TRIPLE,
#                               single-arch (libclang_rt.builtins.a only)
#
# nlvm expects a flat per-target tree (include/wasm32-wasip1 + lib/wasm32-wasip1),
# so we have to reconstruct it from the common headers + the wasip1 delta.
rm -rf ../{include,lib}/wasm32-wasip1
mkdir -p ../{include,lib}/wasm32-wasip1

# Rebuild the flat per-target tree nlvm expects: common headers + target delta.
cp -a $SDK/share/wasi-sysroot/include/. ../include/wasm32-wasip1/

# `c++` contains a copy of the libc++ headers from llvm - use the one from llvm-mingw
rm -r ../include/wasm32-wasip1/c++

# overlay the wasip1 delta (eh/, wasi/version.h) and drop the other targets'
cp -a $SDK/share/wasi-sysroot/include/wasm32-wasip1/. ../include/wasm32-wasip1/
rm -r ../include/wasm32-wasip1/wasm32-*

# wasi-sdk distributes eh and noeh variants of the C++ runtime - the eh variant
# needs libunwind whose headers are in the `eh` folder
mv ../include/wasm32-wasip1/eh/* ../include/wasm32-wasip1
rmdir ../include/wasm32-wasip1/eh

# only static linking used for now
cp -a $SDK/share/wasi-sysroot/lib/wasm32-wasip1/*.{a,o} ../lib/wasm32-wasip1/
# nlvm uses the eh variant of the C++ runtime
cp -a $SDK/share/wasi-sysroot/lib/wasm32-wasip1/eh/*.a ../lib/wasm32-wasip1/

mkdir -p ../lib/clang/$LLVM_MAJ/lib/
rm -rf ../lib/clang/$LLVM_MAJ/lib/wasm32-unknown-wasip1
cp -a $SDK/lib/clang/$LLVM_MAJ/lib/wasm32-unknown-wasip1 ../lib/clang/$LLVM_MAJ/lib/
