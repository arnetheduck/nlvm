#!/bin/bash

set -e

TAG="$(cat llvm/llvm-mingw.version)"

# binaries must match at least the major llvm.version
LLVM_MAJ="$(cat llvm/llvm.version | cut -f1 -d.)"

mkdir -p ext
cd ext

ROOT=llvm-mingw-$TAG-ucrt-x86_64

# Shape of the llvm-mingw distribution (contrast with wasi-sdk):
#
#   include/              <- ONE ucrt-flavored header set shared by all target
#                            triples (incl. c++/v1); the per-triple dirs have
#                            bin/lib/share but NO include/
#   x86_64-w64-mingw32/   <- per-target: target libs live here (crt*.o,
#   aarch64-w64-mingw32/     libucrt.a, libmsvcrt.a, ...)
#   i686-w64-mingw32/
#   armv7-w64-mingw32/
#   lib/                  <- tooling only: clang/, libear/, libscanbuild/
#     clang/23/lib/
#       linux/  windows/  <- clang resource dirs keyed by HOST OS, containing
#                            multi-arch builtins
#   bin/                  <- host tools (clang, lld, ...)
#
# Because headers are shared and not per-target, this script can mostly just
# copy trees around instead of reconstructing anything.

[ -d $ROOT ] || {
  [ -f $ROOT.zip ] || {
    wget https://github.com/mstorsjo/llvm-mingw/releases/download/$TAG/$ROOT.zip
  }

  unzip -q $ROOT.zip
}

[ -d $ROOT/lib/clang/$LLVM_MAJ/lib/windows ] || { echo "LLVM version mismatch"; exit 1 ; }

mkdir -p ../lib/clang/$LLVM_MAJ/lib/
rm -rf ../lib/clang/$LLVM_MAJ/lib/windows
cp -a $ROOT/lib/clang/$LLVM_MAJ/lib/windows ../lib/clang/$LLVM_MAJ/lib/
rm -rf ../x86_64-w64-mingw32
cp -a $ROOT/x86_64-w64-mingw32 ..
cp -a $ROOT/include ../x86_64-w64-mingw32

mkdir -p ../include
rm -rf ../include/c++

# `c++` contains a copy of the libc++ headers from llvm - share with other targets
mv ../x86_64-w64-mingw32/include/c++ ../include/

# A bit messy - we need to copy things both to the local copy of clang we'll be
# building nim with and nlvm itself - there's probably a better way to do this
mkdir -p ../llvm/sta/lib/clang/$LLVM_MAJ/lib
rm -rf ../llvm/sta/lib/clang/$LLVM_MAJ/lib/windows
cp -a $ROOT/lib/clang/$LLVM_MAJ/lib/windows ../llvm/sta/lib/clang/$LLVM_MAJ/lib
rm -rf ../llvm/sta/x86_64-w64-mingw32
cp -a $ROOT/x86_64-w64-mingw32 ../llvm/sta
cp -a $ROOT/include ../llvm/sta/x86_64-w64-mingw32
