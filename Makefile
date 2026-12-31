#NIMFLAGS=--opt:speed --gc:markandsweep
#NIMFLAGS=-d:release
NIMFLAGS=--debuginfo --linedir:on --cc=clang

NLVMFLAGS= --debuginfo --linedir:on --cc=clang

LLVM_MAJ:=$(shell cat llvm/llvm.version | cut -f1 -d.)
LLVM_MIN:=$(shell cat llvm/llvm.version | cut -f2 -d.)
LLVM_PAT:=$(shell cat llvm/llvm.version | cut -f3 -d.)

# Extension for executables on Windows
ifeq ($(OS),Windows_NT)
EXE := .exe
SKIP := -win
LLVM_DLL := llvm/sha/bin/libLLVM-$(LLVM_MAJ).dll
STATIC_OPT := -DLLVM_BUILD_STATIC=1 -DLIBCLANG_BUILD_STATIC=1
# The shared build seems to have trouble with C++ - skip it for now (TODO)
STATIC_LLVM := 1
else
EXE :=
SKIP :=
LLVM_DLL := llvm/sha/lib/libLLVM.so.$(LLVM_MAJ).$(LLVM_MIN)

# Fully static compilation of `nlvm` itself not supported (yet? patches welcome)
STATIC_OPT :=
endif

NIMC=lib/nim/bin/nim$(EXE)
NLVMC=nlvm/nlvm$(EXE)
NLVMR=nlvm/nlvmr$(EXE)

ifdef STATIC_LLVM
	NLVMCFLAGS=-d:staticLLVM
	LLVM_OUT := llvm/sta
	LLVM_DEP := $(LLVM_OUT)/bin/llvm-config$(EXE)
else
	LLVM_OUT := llvm/sha
	LLVM_DEP := $(LLVM_DLL)
	NLVMCFLAGS?=
endif

ifeq ($(OS),Windows_NT)

# Without this change, compiler fails to compile testament with clang that defaults to
# 1mb stack size (vs gcc 2mb)
STACK_LDFLAG := --passl:-Wl,--stack,16777216

# The Windows distribution ships runtime DLLs (OpenSSL, libcurl, PCRE,
# SQLite, ...) that upstream CI drops into bin/ with
# `7z x dist/dlls.zip -obin` before testing. Do the same when building
# nim.exe so the compiler (and programs it builds) can find them next to
# bin/nim.exe. pcre64.dll stands in for the flat zip's contents.
NIM_DLLS := lib/nim/bin/pcre64.dll
lib/nim/dist/dlls.zip:
	mkdir -p lib/nim/dist
	curl -L https://nim-lang.org/download/dlls.zip -o $@
$(NIM_DLLS): lib/nim/dist/dlls.zip
	unzip -o lib/nim/dist/dlls.zip -d lib/nim/bin
	# unzip restores the zip's timestamps, which would re-extract every run
	touch $@

endif

LIBCLANG := lib/clang/$(LLVM_MAJ)

# On windows, the nim DLL dependencies (see NIM_DLLS) live in lib/nim/bin.
# Test binaries compiled by nlvmr run from elsewhere (e.g. lib/nim/testresults),
# so that directory must be on PATH for them to load the DLLs at runtime.
export PATH := $(PWD)/$(LLVM_OUT)/bin:$(PWD)/lib/nim/bin:$(PWD)/lib/nim:$(PATH)

.PHONY: all
all: $(NLVMC)

$(NLVMC) $(NLVMR): $(LIBCLANG)/lib/wasm32-unknown-wasip1/libclang_rt.builtins.a
$(LIBCLANG)/lib/wasm32-unknown-wasip1/libclang_rt.builtins.a:
	./dl-wasi-sysroot.sh

$(NLVMC) $(NLVMR): $(LIBCLANG)/lib/windows/libclang_rt.builtins-x86_64.a
$(LIBCLANG)/lib/windows/libclang_rt.builtins-x86_64.a:
	./dl-llvm-mingw.sh

$(NLVMC) $(NLVMR): $(LIBCLANG)/include/stdint.h
$(LIBCLANG)/include/stdint.h: $(LLVM_OUT)/$(LIBCLANG)/include/stdint.h
	mkdir -p $(LIBCLANG)/
	cp -a $(LLVM_OUT)/$(LIBCLANG)/include $(LIBCLANG)/

$(LLVM_OUT)/$(LIBCLANG)/include/stdint.h: $(LLVM_DEP)

lib/nim/koch$(EXE): $(LLVM_DEP)
	cd lib/nim ;\
	[ -d csources_v3 ] || git clone -q --depth 1 -b master https://github.com/nim-lang/csources_v3.git ;\
	cd csources_v3 ;\
	git pull ;\
	CC=clang $(MAKE) -f makefile
	cd lib/nim ; bin/nim $(NIMFLAGS) c koch

$(NIMC): $(NIM_DLLS) lib/nim/koch$(EXE) lib/nim/compiler/*.nim
	cd lib/nim && ./koch boot $(NIMFLAGS) -d:release --passc:-fPIC --passl:-fPIC $(STACK_LDFLAG)

$(NLVMC): $(NIMC) lib/nim/compiler/*.nim  nlvm/*.nim llvm/*.nim llvm/wrapper.cc lib/nlvm/*
	cd nlvm && time ../$(NIMC) $(NIMFLAGS) $(NLVMCFLAGS) $(STACK_LDFLAG) c nlvm

$(NLVMR): $(NIMC) lib/nim/compiler/*.nim  nlvm/*.nim llvm/*.nim llvm/wrapper.cc lib/nlvm/*
	cd nlvm && time ../$(NIMC) $(NIMFLAGS) -d:release $(NLVMCFLAGS) $(STACK_LDFLAG) -o:nlvmr$(EXE) c nlvm

nlvm/nlvm.ll: $(NLVMC) nlvm/*.nim llvm/*.nim lib/nlvm/*
	cd nlvm && time ./nlvm $(NLVMFLAGS) -o:nlvm.ll $(NLVMCFLAGS) -c c nlvm

nlvm/nlvm.self$(EXE): $(NLVMC)
	cd nlvm && time ./nlvm -o:nlvm.self$(EXE) $(NLVMFLAGS) $(NLVMCFLAGS) c nlvm

nlvm/nlvmr.self$(EXE): $(NLVMR)
	cd nlvm && time ./nlvmr -o:nlvmr.self$(EXE) -d:release $(NLVMFLAGS) $(NLVMCFLAGS) c nlvm

nlvm/nlvm.self.ll: nlvm/nlvm.self$(EXE)
	cd nlvm && time ./nlvm.self -c $(NLVMFLAGS) $(NLVMCFLAGS) -o:nlvm.self.ll c nlvm

.PHONY: compare
compare: nlvm/nlvm.self.ll nlvm/nlvm.ll
	diff -u nlvm/nlvm.self.ll nlvm/nlvm.ll

lib/nim/testament/testament$(EXE): $(NIMC) lib/nim/testament/*.nim
	$(NIMC) -d:release --cc:clang c lib/nim/testament/testament

.PHONY: run-testament run-testament-noskip
run-testament: $(NLVMR) lib/nim/testament/testament$(EXE)
	cd lib/nim; time testament/testament --megatest:off --targets:c "--nim:../../nlvm/nlvmr" --skipFrom:../../skipped-tests$(SKIP).txt all

run-testament-noskip: $(NLVMR) lib/nim/testament/testament$(EXE)
	-cd lib/nim; time testament/testament --megatest:off --targets:c "--nim:../../nlvm/nlvmr" all

# Cross-compiled test runs: nlvmr builds for the target, testament locates the
# artifact via --os (extension) and runs it through --exec (wine / wasmtime).
# Results go to a separate dir so host-test results stay intact; the nimcache
# base is derived from it too, so parallel update-skipped* runs never share
# folders (the per-test cache key doesn't include --os/--cpu).
TESTAMENT_BASE := --megatest:off --targets:c "--nim:../../nlvm/nlvmr"

# refc is broken on wasm32 (nlvm's refc support crashes the linker), so refc
# variants are excluded at the testament level instead of via the skip file:
# --skipMatching inspects the assembled command line, catching both `matrix:`
# variants and `--mm:refc`/`--gc:refc` baked into `cmd:` templates (the latter
# can't be enumerated in a skip file — their test names don't reveal them).
# Both wasi targets need it: update-skipped-wasi regenerates
# skipped-tests-wasi.txt without refc entries, run-testament-wasi skips them
# via the pattern.
WASI_SKIP := --skipMatching:--mm:refc --skipMatching:--gc:refc

# Run testament for a cross target: $(1)=os $(2)=cpu $(3)=exec runner
# $(4)=results dir under lib/nim, $(5)=extra args (e.g. --skipFrom:...).
# Prefix the call with a literal '-' where failing tests must not abort the
# target (update-skipped-* deliberately run the whole suite).
define run-cross-testament
	cd lib/nim; time testament/testament $(TESTAMENT_BASE) --os:$(1) --cpu:$(2) --exec:$(3) --resultsDir:$(4) --nimcacheBase:nimcache-$(4) $(5) all
endef

# Rewrite a results dir into a skipped-tests file: drop reSuccess/reDisabled,
# classify the rest, and emit sorted "<name> # <classification> / <result>" lines.
# $(1)=results dir under lib/nim, $(2)=output file.
define classify-to-skipped
	jq -s '[.[][]|select(.result != "reSuccess" and .result != "reDisabled")]' $(1)/*.json | jq -f classify-errors.jq | jq -r '.[] | "\(.name) # \(.classification) / \(.result)"' | sort > $(2)
endef

# Wine shows a crash dialog on unhandled exceptions; disable it in the prefix
# so the automated test runs stay non-interactive. Idempotent and quiet.
.PHONY: wine-no-crash-dialog
wine-no-crash-dialog:
	WINEDEBUG=-all wine reg add 'HKCU\Software\Wine\WineDbg' /v ShowCrashDialog /t REG_DWORD /d 0 /f >/dev/null 2>&1 || true

# Wine runs under LIBGL_ALWAYS_SOFTWARE=1 / WINEDEBUG=-all: without them
# every wine64 startup prints MESA-EGL/wine debug spew into the test's
# captured output (worse under parallel runs, when DRI fds race), which
# turned otherwise-passing tests into spurious reOutputsDiffer failures.
WINE_ENV := LIBGL_ALWAYS_SOFTWARE=1 WINEDEBUG=-all

.PHONY: run-testament-wine
run-testament-wine: $(NLVMR) lib/nim/testament/testament$(EXE) wine-no-crash-dialog
	$(WINE_ENV) $(call run-cross-testament,windows,amd64,wine64,testresults-win,--skipFrom:../../skipped-tests-wine.txt)

.PHONY: run-testament-wasi
run-testament-wasi: $(NLVMR) lib/nim/testament/testament$(EXE)
	$(call run-cross-testament,wasip1,wasm32,wasmtime,testresults-wasi,$(WASI_SKIP) --skipFrom:../../skipped-tests-wasi.txt)

.PHONY: test
test: run-testament
	@-make stats

# Output suitable for sticking into skipped-tests.txt (with classification comments)
# duplicate entries are merged by the classifier
update-skipped: run-testament-noskip
	@-$(call classify-to-skipped,lib/nim/testresults,skipped-tests$(SKIP).txt)
	@-make stats

# Regenerate the cross-target skip lists (run without --skipFrom first)
.PHONY: update-skipped-wine
update-skipped-wine: $(NLVMR) lib/nim/testament/testament$(EXE) wine-no-crash-dialog
	-$(WINE_ENV) $(call run-cross-testament,windows,amd64,wine64,testresults-win,)
	@-$(call classify-to-skipped,lib/nim/testresults-win,skipped-tests-wine.txt)

.PHONY: update-skipped-wasi
update-skipped-wasi: $(NLVMR) lib/nim/testament/testament$(EXE)
	-$(call run-cross-testament,wasip1,wasm32,wasmtime,testresults-wasi,$(WASI_SKIP))
	@-$(call classify-to-skipped,lib/nim/testresults-wasi,skipped-tests-wasi.txt)

# Refresh every skip list; `make -j3 update-skipped-all` runs the three in
# parallel (safe: disjoint results/nimcache dirs).
.PHONY: update-skipped-all
update-skipped-all: update-skipped update-skipped-wine update-skipped-wasi

.PHONY: badeggs.json
badeggs.json:
	@-jq -s '[.[][]|select(.result != "reSuccess" and .result != "reDisabled" and .result != "reCodeNotFound")]' lib/nim/testresults/*.json | jq -f classify-errors.jq > badeggs.json

.PHONY: stats
stats: badeggs.json
	@-jq 'group_by(.classification) | map({(first.classification): length}) | add' badeggs.json
	@-jq -s '. | flatten | unique_by(.name) | group_by(.result) | map({(first.result): (length)}) | add' lib/nim/testresults/*json
	@-jq -s '. | flatten | unique_by(.name) | {bad: ([.[] | select(.result != "reSuccess" and .result != "reDisabled")] | length), ok: ([.[] | select(.result == "reSuccess")] | length)}' lib/nim/testresults/*json
.PHONY: t2
t2:
	cp -r lib/nim/testresults tr2

.PHONY: self
self: nlvm/nlvm.self

.PHONY: clean
clean:
	rm -rf $(NLVMC) $(NLVMR) nlvm/nlvm.ll nlvm/nlvm.self.ll nlvm/nlvm.self$(EXE) lib/nim/testresults/ lib/nim/testresults-win/ lib/nim/testresults-wasi/

# developer build - build all of llvm including tooling like IR inspectors etc
# for the right version of LLVM
$(LLVM_DLL):
	sh ./make-llvm.sh sha "" \
		-DLLVM_BUILD_LLVM_DYLIB=1 \
		-DLLVM_LINK_LLVM_DYLIB=1 \
		-DLLVM_ENABLE_ASSERTIONS=1 \
		-DCMAKE_BUILD_TYPE=RelWithDebInfo

# We only need a subset of the build in CI / statically linked release builds
llvm/sta/bin/llvm-config$(EXE):
	sh ./make-llvm.sh sta "clang-libraries lld-libraries llvm-libraries llvm-config tools/llvm-ar/all" \
		-DLLVM_BUILD_LLVM_DYLIB=0 \
		-DLLVM_LINK_LLVM_DYLIB=0 \
		-DLIBCLANG_BUILD_STATIC=On \
		$(STATIC_OPT) \
		-DLLVM_ENABLE_ASSERTIONS=0 \
		-DCMAKE_BUILD_TYPE=Release

.PHONY: prepare-llvm
prepare-llvm: $(LLVM_DEP)

.PHONY: prepare-nim
prepare-nim: $(NIMC)

.PHONY: docker
docker:
	docker build . -t nlvm --no-cache

.PHONY: examples

examples: $(NLVMR) examples/wasm-fib-rt/fib.wasm
examples/wasm-fib-rt/fib.wasm: $(NLVMC) examples/wasm-fib-rt/fib.nim
	$(NLVMR) c examples/wasm-fib-rt/fib.nim

examples: $(NLVMR) examples/wasm-fib-web/fib.wasm
examples/wasm-fib-web/fib.wasm: $(NLVMC) examples/wasm-fib-web/fib.nim
	$(NLVMR) c examples/wasm-fib-web/fib.nim

