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

  tar xvf $SDK.tar.gz
}
[ -d $SDK/lib/clang/$LLVM_MAJ ] || { echo "LLVM version mismatch"; exit 1 ; }

# The wasi sysroot is different from mingw in that it lives as a subfolder of
# include/lib instead of being a top-level on its own - further investigation
# needed
rm -rf ../{include,lib}/wasm32-wasip1
mkdir -p ../include
mkdir -p ../lib/wasm32-wasip1

# Since wasi-sdk 35 the sysroot headers are deduplicated: the common headers
# live directly in include/, the per-target dirs hold only target-specific
# deltas (eh/, wasi/version.h). Rebuild the flat per-target tree nlvm expects:
# common headers + target delta.
mkdir -p ../include/wasm32-wasip1
cp -a $SDK/share/wasi-sysroot/include/. ../include/wasm32-wasip1/

# Use the c++ headers from mingw
rm -r ../include/wasm32-wasip1/c++

# overlay the wasip1 delta (eh/, wasi/version.h) and drop the other targets'
cp -a $SDK/share/wasi-sysroot/include/wasm32-wasip1/. ../include/wasm32-wasip1/
rm -r ../include/wasm32-wasip1/wasm32-*

# wasi-sdk distributes eh and noeh variants of the C++ runtime - this appears
# to be a distribution choice that is not reflected in the sysroot itself, so
# we need to copy one of them to the sysroot for nlvm to use. Flatten the
# libunwind headers from eh/ into the target include dir.
mv ../include/wasm32-wasip1/eh/* ../include/wasm32-wasip1
rmdir ../include/wasm32-wasip1/eh

cp -a $SDK/share/wasi-sysroot/lib/wasm32-wasip1/*.{a,o} ../lib/wasm32-wasip1/
# nlvm uses the eh variant of the C++ runtime
cp -a $SDK/share/wasi-sysroot/lib/wasm32-wasip1/eh/*.a ../lib/wasm32-wasip1/

mkdir -p ../lib/clang/$LLVM_MAJ/lib/
rm -rf ../lib/clang/$LLVM_MAJ/lib/wasm32-unknown-wasip1
cp -a $SDK/lib/clang/$LLVM_MAJ/lib/wasm32-unknown-wasip1 ../lib/clang/$LLVM_MAJ/lib/
