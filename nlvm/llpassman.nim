# nlvm - LLVM new-pass-manager (PassBuilder) plumbing
#
# nlvm generates a single LLVM module and runs optimizations through the
# LLVM-C `LLVMRunPasses` entry point (llvm/llvm/Transforms/PassBuilder.nim),
# i.e. the new pass manager. The legacy pass manager (`LLVMCreatePassManager`
# & friends, still present in the generated llvm bindings) is not used
# anywhere in nlvm.
#
# This module is the single place that decides *which* pipeline runs and
# *how* the PassBuilder is configured, so that the AOT path (`writeOutput`),
# the JIT path (`runModule`, nimscript) and the target-machine creation in
# `myOpen` cannot drift apart. See `doc/passman.md` for the inventory of
# available passes and why the stock `default<O*>` / `lto-pre-link<O*>`
# pipelines are (mostly) all nlvm needs.

import std/[os, strutils], compiler/[msgs, options], llvm/llvm

type
  LtoKind* = enum
    ## Link-time optimization mode for the whole program.
    ##
    ## Only Full LTO is supported. ThinLTO is blocked by the LLVM-C
    ## API surface nlvm binds: there is no summary-aware bitcode
    ## writer (only `LLVMWriteBitcodeToFile`), and running
    ## `thinlto-pre-link` through `LLVMRunPasses` does not produce
    ## the unified-LTO summary `ld.lld --lto=thin` requires (verified
    ## against LLVM 23.1.6). `-flto=thin` is therefore accepted and
    ## downgraded to Full with a warning (see `myOpen` in llgen.nim).
    ltoNone
    ltoFull

  LlOptLevel* = enum
    ## Optimization level, as far as the pass pipeline is concerned.
    ##
    ## There is deliberately no `Os`/`Oz` variant: LLVM 23 removed those
    ## levels from the PassBuilder pipeline strings ("The optimization
    ## level "Os" is no longer supported. Use O2 in conjunction with the
    ## optsize attribute instead."). Size optimization is therefore
    ## expressed as `default<O2>` plus the per-function `optsize`
    ## attribute, which llgen sets whenever `optOptimizeSize` is in
    ## effect (see `addNimFunction` in llgen.nim).
    llO0
    llO1
    llO2
    llO3

proc optLevelFromConfig*(conf: ConfigRef): LlOptLevel =
  ## Map Nim's `--opt` selection onto an LLVM level.
  ##
  ## Preserves the previous behaviour of nlvm (speed -> O3, everything
  ## else -> O0) except that size now maps to O2+`optsize` instead of a
  ## bare O2. Nim has no O1 knob; O1 is reachable only via the
  ## `--llvm-passes` override.
  if optOptimizeSpeed in conf.options:
    llO3
  elif optOptimizeSize in conf.options:
    llO2
  else:
    llO0

proc pipelineName*(level: LlOptLevel, lto: LtoKind): string =
  let base = if lto == ltoFull: "lto-pre-link" else: "default"
  base & "<O" & $level.ord & ">"

proc ltoLevel*(conf: ConfigRef): int =
  ## The `O<n>` level to pass to the linker (`--lto-O<n>`) and to
  ## clang when compiling C sources for LTO. Kept in step with the
  ## IR pipeline: `--lto-O2` is LLD's default, but `--opt:speed`
  ## must actually reach the post-link pipeline.
  case optLevelFromConfig(conf)
  of llO0: 0
  of llO1: 1
  of llO2: 2
  of llO3: 3

proc lldLtoArgs*(conf: ConfigRef, lto: LtoKind): seq[string] =
  ## Flags for the ELF `ld.lld` linker. The COFF driver and `wasm-ld`
  ## have no `--lto=full` flag - they enable LTO via `--lto-O<n>`
  ## alone, so those callers use only the `--lto-O<n>` element.
  if lto == ltoFull:
    @["--lto=full", "--lto-O" & $ltoLevel(conf)]
  else:
    @[]

proc clangLtoArgs*(conf: ConfigRef, lto: LtoKind): seq[string] =
  ## Flags for the builtin clang when compiling C sources, so the C
  ## objects join the same LTO unit as the Nim bitcode instead of
  ## being precompiled at the default `-O0`.
  if lto == ltoFull:
    # -funified-lto is mandatory in LLVM 23: without it clang emits
    # non-unified summaries that ld.lld --lto=full rejects.
    @["-funified-lto", "-flto=full", "-O" & $ltoLevel(conf)]
  else:
    @[]

proc codeGenOptLevel*(level: LlOptLevel): CodeGenOptLevel =
  ## Code-generation level for `nimCreateTargetMachine`, kept in step with
  ## the IR pipeline so O0 does not silently get O2 code generation.
  case level
  of llO0: CodeGenLevelNone
  of llO1: CodeGenLevelLess
  of llO2: CodeGenLevelDefault
  of llO3: CodeGenLevelAggressive

proc configurePassBuilderOptions*(
    options: PassBuilderOptionsRef,
    level: LlOptLevel,
    verifyEach: bool,
    debugLogging: bool,
) =
  ## Tune the PassBuilder for the code nlvm emits.
  ##
  ## The stock `default<O*>` pipelines already enable the passes that
  ## matter for Nim (mem2reg/SROA for the alloca-heavy IR, the inliner,
  ## LICM, loop-vectorize/SLP at O2+, mergefunc, deadargelim, ...), so
  ## this only makes the level-dependent switches explicit instead of
  ## leaving them to PassBuilder defaults that could change underneath
  ## us. Deliberately *not* set:
  ##  * inliner threshold - PassBuilder's per-level default (225 at O2,
  ##    275 at O3) already accounts for the many tiny Nim helpers;
  ##    lowering it inlines runtime helpers into every caller and
  ##    bloats the single-module build.
  ##  * AA pipeline - the default (basic, scoped-noalias, tbaa, type,
  ##    ... via `globals-aa`/function AA) is what the default pipeline
  ##    expects; nlvm emits `noalias` only where it is provably true.
  ##  * LICM MSSA caps, loop interleaving - defaults are fine for the
  ##    short, pointer-heavy loops Nim generates.
  ##  * PGO / sample-profile / call-graph profile - nlvm has no profile
  ##    input yet; see doc/passman.md.
  # The generated bindings use C `Bool` (cint), not Nim `bool`.
  proc b(x: bool): Bool =
    Bool(if x: 1 else: 0)

  passBuilderOptionsSetVerifyEach(options, b(verifyEach))
  passBuilderOptionsSetDebugLogging(options, b(debugLogging))
  if level != llO0:
    passBuilderOptionsSetLoopInterleaving(options, b(true))
    passBuilderOptionsSetLoopVectorization(options, b(true))
    passBuilderOptionsSetLoopUnrolling(options, b(true))
  if level in {llO2, llO3}:
    passBuilderOptionsSetSLPVectorization(options, b(true))
    passBuilderOptionsSetMergeFunctions(options, b(true))

proc llvmPassmanFlags*(): tuple[passes: string, verifyEach: bool, debugLogging: bool] =
  ## Escape hatches for experimenting with the new pass manager, read
  ## from the original command line:
  ##   `--llvm-passes=<pipeline>`  run this `opt -passes` string instead
  ##                               of the generated `default<O*>` pipeline
  ##   `--llvm-verify-each`        verify the module after every pass
  ##   `--llvm-passman-debug`      PassBuilder debug logging
  ## These are *not* forwarded to LLVM's own `parseCommandLineOptions`
  ## (see `myOpen`); they are consumed here only.
  result.verifyEach = "--llvm-verify-each" in commandLineParams()
  result.debugLogging = "--llvm-passman-debug" in commandLineParams()
  let params = commandLineParams()
  for i, p in params:
    if p.startsWith("--llvm-passes="):
      result.passes = p["--llvm-passes=".len .. ^1]
    elif p == "--llvm-passes" and i + 1 < params.len:
      result.passes = params[i + 1]

proc runWasmEHPrepare*(conf: ConfigRef, m: ModuleRef, tm: TargetMachineRef) =
  ## WebAssembly funclet EH: `wasm-eh-prepare` is not part of the
  ## `default<O*>` pipeline, so it must run explicitly before
  ## optimization to prepare the catchpad/cleanuppad structure for
  ## the wasm backend (see `runOptimizers` in llgen.nim).
  let
    options = createPassBuilderOptions()
    error = runPasses(m, "wasm-eh-prepare", tm, options)
  if error != nil:
    let err = getErrorMessage(error)
    conf.internalError($err)
    disposeErrorMessage(err)
  disposePassBuilderOptions(options)

proc runPassPipeline*(
    conf: ConfigRef, m: ModuleRef, tm: TargetMachineRef, lto: LtoKind
) =
  ## Run the new-pass-manager pipeline over `m`. On error this is a
  ## compiler-internal error: the IR we generated must be optimizable,
  ## and silently emitting unoptimized code would hide a bug.
  let
    flags = llvmPassmanFlags()
    level = optLevelFromConfig(conf)
    passes =
      if flags.passes.len > 0:
        flags.passes
      else:
        pipelineName(level, lto)
    options = createPassBuilderOptions()

  configurePassBuilderOptions(options, level, flags.verifyEach, flags.debugLogging)

  let error = runPasses(m, passes, tm, options)
  if error != nil:
    let err = getErrorMessage(error)
    conf.internalError("LLVM pass pipeline '" & passes & "' failed: " & $err)
    disposeErrorMessage(err)

  disposePassBuilderOptions(options)
