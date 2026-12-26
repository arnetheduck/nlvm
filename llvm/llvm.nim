# nlvm - llvm IR generator for Nim
# Copyright (c) Jacek Sieka 2016
# See the LICENSE file for license info (doh!)

import std/[os, pathnorm, strutils]

const
  currentSourceDir = currentSourcePath.parentDir.normalizePath(dirSep = '/')
  LLVMVersion* =
    staticRead(normalizePath(currentSourceDir / "llvm.version", dirSep = '/'))
  LLVMMaj* = parseInt(LLVMVersion.split('.')[0])
  LLVMMin* = parseInt(LLVMVersion.split('.')[1])
  LLVMPat* = parseInt(LLVMVersion.split('.')[2])
  LLVMLib = "" #fmt"libLLVM-{LLVMMaj}.so"
  LLVMRoot = currentSourceDir / "llvm-project" / "llvm"
  LLDRoot = currentSourceDir / "llvm-project" / "lld"

{.passL: "-llldCOFF".}
{.passL: "-llldELF".}
{.passL: "-llldWasm".}
{.passL: "-llldMinGW".}
{.passL: "-llldCommon".}

const
  ClangRoot* = currentSourceDir / "llvm-project" / "clang"
  CLangLib* = "" # libclang shared library (empty for static builds)

when defined(staticLLVM):
  const LLVMOut = currentSourceDir / "sta"
  # Static linking: use --start-group/--end-group so linker iterates through libs until all symbols resolved
  # This handles the complex dependency graph without needing exact ordering
  {.passL: "-Wl,--start-group".}

  {.passL: gorge(currentSourceDir / "sta/bin/llvm-config --libs all").}

  {.passL: "-lclangAnalysis".}
  {.passL: "-lclangAnalysisFlowSensitive".}
  {.passL: "-lclangAnalysisFlowSensitiveModels".}
  {.passL: "-lclangAnalysisLifetimeSafety".}
  {.passL: "-lclangAPINotes".}
  {.passL: "-lclangAST".}
  {.passL: "-lclangASTMatchers".}
  {.passL: "-lclangBasic".}
  {.passL: "-lclangCodeGen".}
  {.passL: "-lclangCrossTU".}
  {.passL: "-lclangDependencyScanning".}
  {.passL: "-lclangDirectoryWatcher".}
  {.passL: "-lclangDriver".}
  {.passL: "-lclangDynamicASTMatchers".}
  {.passL: "-lclangEdit".}
  {.passL: "-lclangExtractAPI".}
  {.passL: "-lclangFormat".}
  {.passL: "-lclangFrontend".}
  {.passL: "-lclangFrontendTool".}
  {.passL: "-lclangHandleCXX".}
  {.passL: "-lclangHandleLLVM".}
  {.passL: "-lclangIndex".}
  {.passL: "-lclangIndexSerialization".}
  {.passL: "-lclangInstallAPI".}
  {.passL: "-lclangInterpreter".}
  {.passL: "-lclangLex".}
  {.passL: "-lclangOptions".}
  {.passL: "-lclangParse".}
  {.passL: "-lclangRewrite".}
  {.passL: "-lclangRewriteFrontend".}
  {.passL: "-lclangSema".}
  {.passL: "-lclangScalableStaticAnalysisAnalyses".}
  {.passL: "-lclangScalableStaticAnalysisCore".}
  {.passL: "-lclangScalableStaticAnalysisFrontend".}
  {.passL: "-lclangScalableStaticAnalysisSourceTransformation".}
  {.passL: "-lclangScalableStaticAnalysisTool".}
  {.passL: "-lclangSerialization".}
  {.passL: "-lclangStaticAnalyzerCheckers".}
  {.passL: "-lclangStaticAnalyzerCore".}
  {.passL: "-lclangStaticAnalyzerFrontend".}
  {.passL: "-lclangSupport".}
  {.passL: "-lclangTooling".}
  {.passL: "-lclangToolingASTDiff".}
  {.passL: "-lclangToolingCore".}
  {.passL: "-lclangToolingInclusions".}
  {.passL: "-lclangToolingInclusionsStdlib".}
  {.passL: "-lclangToolingRefactoring".}
  {.passL: "-lclangToolingSyntax".}
  {.passL: "-lclangTransformer".}
  {.passL: "-lclangUnifiedSymbolResolution".}
  {.passL: "-l:libclang.a".}

  {.passL: "-Wl,--end-group".}
else:
  const LLVMOut = currentSourceDir / "sha"

  {.passL: "-lclang-cpp".} # Full clang C++ library (needed for most libclang features)
  {.passL: "-lclang".}

  when defined(windows):
    import strformat
    {.passL: &"-lLLVM-{LLVMMaj}".}
  else:
    {.passL: "-lLLVM".}
    {.passL: "-Wl,'-rpath=$ORIGIN/../llvm/sha/lib/'".}

  {.passC: "-I" & LLVMOut / "include".}
  {.passC: "-I" & LLVMRoot / "include".}

{.passL: "-lz".}
{.passL: "-lzstd".}

{.passC: "-I" & LLDRoot / "include".}

{.passL: "-flto=thin".}
{.passL: gorge(LLVMOut / "bin/llvm-config --ldflags").}
{.passL: gorge(LLVMOut / "bin/llvm-config --system-libs").}

when defined(windows):
  {.passL: "-lversion".} # version.dll needed by the driver

const LLVMCFlags = gorge(LLVMOut / "bin/llvm-config --cxxflags")
{.compile("wrapper.cc", LLVMCFlags).}

# To integrate clang, we simply recycle the `main` function of clang itself and
# control it with command-line flags
{.compile(ClangRoot & "/tools/driver/driver.cpp", LLVMCFlags).}
{.compile(ClangRoot & "/tools/driver/cc1_main.cpp", LLVMCFlags).}
{.compile(ClangRoot & "/tools/driver/cc1as_main.cpp", LLVMCFlags).}
{.compile(ClangRoot & "/tools/driver/cc1gen_reproducer_main.cpp", LLVMCFlags).}

{.passC: "-I" & ClangRoot / "include".}
{.passC: "-I" & LLVMOut / "tools" / "clang" / "include".}

# Includes and helpers for generated code
type OpaqueMemoryBuffer = object

type
  # Opaque handles to various things
  OpaqueAttributeRef {.pure, final.} = object
  OpaqueContext {.pure, final.} = object
  OpaqueModule {.pure, final.} = object
  OpaqueType {.pure, final.} = object
  OpaqueValue {.pure, final.} = object
  OpaqueBasicBlock {.pure, final.} = object
  OpaqueBuilder {.pure, final.} = object
  OpaqueModuleProvider {.pure, final.} = object
  OpaquePassManager {.pure, final.} = object
  OpaqueUse {.pure, final.} = object
  OpaqueDiagnosticInfo {.pure, final.} = object
  OpaqueTargetMachine {.pure, final.} = object
  OpaqueMetaData {.pure, final.} = object
  OpaqueDIBuilder {.pure, final.} = object
  target {.pure, final.} = object
  OpaqueJITEventListener {.pure, final.} = object
  OpaqueNamedMDNode {.pure, final.} = object
  opaqueValueMetadataEntry {.pure, final.} = object
  comdat {.pure, final.} = object
  opaqueModuleFlagEntry {.pure, final.} = object
  OpaqueBinary {.pure, final.} = object
  OpaqueDbgRecord {.pure, final.} = object
  OpaqueError {.pure, final.} = object
  OpaquePassBuilderOptions {.pure, final.} = object

  ## Orc.nim
  OrcOpaqueExecutionSession {.pure, final.} = object
  OrcOpaqueSymbolStringPool {.pure, final.} = object
  OrcOpaqueJITDylib {.pure, final.} = object
  OrcOpaqueSymbolStringPoolEntry {.pure, final.} = object
  OrcOpaqueMaterializationUnit {.pure, final.} = object
  OrcOpaqueMaterializationResponsibility {.pure, final.} = object
  OrcOpaqueResourceTracker {.pure, final.} = object
  OrcOpaqueDefinitionGenerator {.pure, final.} = object
  OrcOpaqueLookupState {.pure, final.} = object
  OrcOpaqueThreadSafeContext {.pure, final.} = object
  OrcOpaqueThreadSafeModule {.pure, final.} = object
  OrcOpaqueJITTargetMachineBuilder {.pure, final.} = object
  OrcOpaqueObjectLayer {.pure, final.} = object
  OrcOpaqueObjectLinkingLayer {.pure, final.} = object
  OrcOpaqueIRTransformLayer {.pure, final.} = object
  OrcOpaqueObjectTransformLayer {.pure, final.} = object
  OrcOpaqueIndirectStubsManager {.pure, final.} = object
  OrcOpaqueLazyCallThroughManager {.pure, final.} = object
  OrcOpaqueDumpObjects {.pure, final.} = object

  ## ExecutionEngine.nim
  OpaqueGenericValue {.pure, final.} = object
  OpaqueExecutionEngine {.pure, final.} = object
  OpaqueMCJITMemoryManager {.pure, final.} = object

  ## LLJIT.nim
  OrcOpaqueLLJITBuilder {.pure, final.} = object
  OrcOpaqueLLJIT {.pure, final.} = object

  OpaqueTargetData {.pure, final.} = object
  OpaqueTargetLibraryInfotData {.pure, final.} = object

  OpaqueOperandBundle {.pure, final.} = object
  OpaqueTargetMachineOptions {.pure, final.} = object

  Opcode* {.size: sizeof(cint).} = enum
    Ret = 1
    Br = 2
    Switch = 3
    IndirectBr = 4
    Invoke = 5 ##  removed 6 due to API changes
    Unreachable = 7
    Add = 8
    FAdd = 9
    Sub = 10
    FSub = 11
    Mul = 12
    FMul = 13
    UDiv = 14
    SDiv = 15
    FDiv = 16
    URem = 17
    SRem = 18
    FRem = 19 ##  Logical Operators
    Shl = 20
    LShr = 21
    AShr = 22
    And = 23
    Or = 24
    Xor = 25 ##  Memory Operators
    Alloca = 26
    Load = 27
    Store = 28
    GetElementPtr = 29 ##  Cast Operators
    Trunc = 30
    ZExt = 31
    SExt = 32
    FPToUI = 33
    FPToSI = 34
    UIToFP = 35
    SIToFP = 36
    FPTrunc = 37
    FPExt = 38
    PtrToInt = 39
    IntToPtr = 40
    BitCast = 41
    ICmp = 42
    FCmp = 43
    PHI = 44
    Call = 45
    Select = 46
    UserOp1 = 47
    UserOp2 = 48
    VAArg = 49
    ExtractElement = 50
    InsertElement = 51
    ShuffleVector = 52
    ExtractValue = 53
    InsertValue = 54
    Fence = 55
    AtomicCmpXchg = 56
    AtomicRMW = 57 ##  Exception Handling Operators
    Resume = 58
    LandingPad = 59
    AddrSpaceCast = 60 ##  Other Operators
    CleanupRet = 61
    CatchRet = 62
    CatchPad = 63
    CleanupPad = 64
    CatchSwitch = 65
    FNeg = 66 ##  Standard Binary Operators
    CallBr = 67 ##  Standard Unary Operators
    Freeze = 68 ##  Atomic operators

  ByteOrdering* {.size: sizeof(cint).} = enum
    BigEndian
    LittleEndian

include llvm/Types
include llvm/Support

include llvm/Analysis
include llvm/Comdat
include llvm/Core
include llvm/DebugInfo
include llvm/BitReader
include llvm/BitWriter
include llvm/Error
include llvm/IRReader
include llvm/Linker
include llvm/Target
include llvm/TargetMachine
include llvm/Transforms/PassBuilder

include llvm/ExecutionEngine
include llvm/Orc
include llvm/OrcEE
include llvm/LLJIT

include preprocessed

# http://www.dwarfstd.org/doc/DWARF4.pdf
const
  DW_ATE_address* = 0x01.cuint
  DW_ATE_boolean* = 0x02.cuint
  DW_ATE_complex_float* = 0x03.cuint
  DW_ATE_float* = 0x04.cuint
  DW_ATE_signed* = 0x05.cuint
  DW_ATE_signed_char* = 0x06.cuint
  DW_ATE_unsigned* = 0x07.cuint
  DW_ATE_unsigned_char* = 0x08.cuint
  DW_ATE_imaginary_float* = 0x09.cuint
  DW_ATE_packed_decimal* = 0x0a.cuint
  DW_ATE_numeric_string* = 0x0b.cuint
  DW_ATE_edited* = 0x0c.cuint
  DW_ATE_signed_fixed* = 0x0d.cuint
  DW_ATE_unsigned_fixed* = 0x0e.cuint
  DW_ATE_decimal_float* = 0x0f.cuint
  DW_ATE_UTF* = 0x10.cuint
  DW_ATE_lo_user* = 0x80.cuint
  DW_ATE_hi_user* = 0xff.cuint

proc getModuleDataLayout*(
  m: ModuleRef
): TargetDataRef {.importc: "LLVMGetModuleDataLayout", dynlib: LLVMLib.}

proc typeOfX*(val: ValueRef): TypeRef {.importc: "LLVMTypeOf", dynlib: LLVMLib.}

template oaAddr(v: openArray): untyped =
  if v.len > 0:
    v[0].unsafeAddr
  else:
    nil

template oaLen(v: openArray): cuint =
  v.len.uint32

template clen(v: string | seq | openArray): csize_t =
  v.len.csize_t

proc nimAddModuleFlag*(
  m: ModuleRef, name: cstring, value: uint32
) {.importc: "LLVMNimAddModuleFlag".}

proc dIBuilderCreateSubroutineType*(
    d: DIBuilderRef, file: MetadataRef, parameterTypes: openArray[MetadataRef]
): MetadataRef =
  dIBuilderCreateSubroutineType(
    d, nil, parameterTypes.oaAddr, parameterTypes.oaLen, DIFlagZero
  )

proc dIBuilderCreateFunction*(
    d: DIBuilderRef,
    scope: MetadataRef,
    name: string,
    linkageName: string,
    file: MetadataRef,
    lineNo: cuint,
    ty: MetadataRef,
    isLocalToUnit: bool,
    isDefinition: bool,
    scopeLine: cuint,
    flags: cuint,
    isOptimized: bool,
): MetadataRef =
  let flags = cast[DIFlags](flags)
  dIBuilderCreateFunction(
    d, scope, name.cstring, name.clen, linkageName.cstring, linkageName.clen, file,
    lineNo, ty, isLocalToUnit.Bool, isDefinition.Bool, scopeLine, flags,
    isOptimized.Bool,
  )

proc dIBuilderCreateBasicType*(
    d: DIBuilderRef,
    name: string,
    bits: uint64,
    encoding: cuint,
    flags: DIFlags = DIFlagZero,
): MetadataRef =
  dIBuilderCreateBasicType(d, name.cstring, name.clen, bits, encoding, flags)

proc dIBuilderCreatePointerType*(
    d: DIBuilderRef, pointeeTy: MetadataRef, bits: uint64, align: uint32, name: string
): MetadataRef =
  dIBuilderCreatePointerType(d, pointeeTy, bits, align, 0, name.cstring, name.clen)

proc dIBuilderCreateStructType*(
    d: DIBuilderRef,
    scope: MetadataRef,
    name: string,
    file: MetadataRef,
    lineNumber: cuint,
    sizeBits: uint64,
    alignBits: uint32,
    flags: cuint,
    derivedFrom: MetadataRef,
    elements: openArray[MetadataRef],
    runtimeLang: cuint,
    vtableHolder: MetadataRef,
    uniqueId: string,
): MetadataRef =
  let flags = cast[DIFlags](flags)
  dIBuilderCreateStructType(
    d, scope, name.cstring, name.clen, file, lineNumber, sizeBits, alignBits, flags,
    derivedFrom, elements.oaAddr, elements.oaLen, runtimeLang, vtableHolder,
    uniqueId.cstring, uniqueId.clen,
  )

proc dIBuilderCreateUnionType*(
    d: DIBuilderRef,
    scope: MetadataRef,
    name: string,
    file: MetadataRef,
    lineNumber: cuint,
    sizeBits: uint64,
    alignBits: uint32,
    flags: cuint,
    elements: openArray[MetadataRef],
    runtimeLang: cuint,
    uniqueId: string,
): MetadataRef =
  let flags = cast[DIFlags](flags)
  dIBuilderCreateUnionType(
    d, scope, name.cstring, name.clen, file, lineNumber, sizeBits, alignBits, flags,
    elements.oaAddr, elements.oaLen, runtimeLang, uniqueId.cstring, uniqueId.clen,
  )

proc dIBuilderCreateEnumerationType*(
    d: DIBuilderRef,
    scope: MetadataRef,
    name: string,
    file: MetadataRef,
    lineNumber: cuint,
    sizeBits: uint64,
    alignBits: uint32,
    elements: openArray[MetadataRef],
    classTy: MetadataRef,
): MetadataRef =
  dIBuilderCreateEnumerationType(
    d, scope, name.cstring, name.clen, file, lineNumber, sizeBits, alignBits,
    elements.oaAddr, elements.oaLen, classTy,
  )

proc dIBuilderCreateEnumerator*(
    d: DIBuilderRef, name: string, value: int64, isUnsigned: bool
): MetadataRef =
  dIBuilderCreateEnumerator(d, name.cstring, name.clen, value, isUnsigned.Bool)

proc dIBuilderCreateMemberType*(
    d: DIBuilderRef,
    scope: MetadataRef,
    name: string,
    file: MetadataRef,
    lineNo: cuint,
    sizeBits: uint64,
    alignBits: uint32,
    offsetBits: uint64,
    flags: cuint,
    ty: MetadataRef,
): MetadataRef =
  let flags = cast[DIFlags](flags)
  dIBuilderCreateMemberType(
    d, scope, name.cstring, name.clen, file, lineNo, sizeBits, alignBits, offsetBits,
    flags, ty,
  )

proc dIBuilderCreateGlobalVariableExpression*(
    d: DIBuilderRef,
    context: MetadataRef,
    name: string,
    linkageName: string,
    file: MetadataRef,
    lineNo: cuint,
    ty: MetadataRef,
    isLocalToUnit: bool,
    exp: MetadataRef,
    decl: MetadataRef,
    alignBits: uint32,
): MetadataRef =
  dIBuilderCreateGlobalVariableExpression(
    d, context, name.cstring, name.clen, linkageName.cstring, linkageName.clen, file,
    lineNo, ty, isLocalToUnit.Bool, exp, decl, alignBits,
  )

proc dIBuilderCreateAutoVariable*(
    d: DIBuilderRef,
    scope: MetadataRef,
    name: string,
    file: MetadataRef,
    lineNo: cuint,
    ty: MetadataRef,
    alwaysPreserve: bool,
    flags: cuint,
    alignBits: uint32,
): MetadataRef =
  let flags = cast[DIFlags](flags)
  dIBuilderCreateAutoVariable(
    d, scope, name.cstring, name.clen, file, lineNo, ty, alwaysPreserve.Bool, flags,
    alignBits,
  )

proc dIBuilderCreateParameterVariable*(
    d: DIBuilderRef,
    scope: MetadataRef,
    name: string,
    argNo: cuint,
    file: MetadataRef,
    lineNo: cuint,
    ty: MetadataRef,
    alwaysPreserve: bool,
    flags: cuint,
): MetadataRef =
  let flags = cast[DIFlags](flags)
  dIBuilderCreateParameterVariable(
    d, scope, name.cstring, name.clen, argNo, file, lineNo, ty, alwaysPreserve.Bool,
    flags,
  )

proc dIBuilderCreateArrayType*(
    d: DIBuilderRef,
    size: uint64,
    alignBits: uint32,
    ty: MetadataRef,
    subscripts: openArray[MetadataRef],
): MetadataRef =
  dIBuilderCreateArrayType(d, size, alignBits, ty, subscripts.oaAddr, subscripts.oaLen)

proc dIBuilderGetOrCreateArray*(
    d: DIBuilderRef, p: openArray[MetadataRef]
): MetadataRef =
  dIBuilderGetOrCreateArray(d, p.oaAddr, p.oaLen.csize_t)

proc nimDICompositeTypeSetTypeArray*(
  d: DIBuilderRef, compositeTy: MetadataRef, tyArray: MetadataRef
) {.importc: "LLVMNimDICompositeTypeSetTypeArray".}

proc addModuleFlag*(
    m: ModuleRef, behavior: ModuleFlagBehavior, key: string, val: MetadataRef
) =
  addModuleFlag(m, behavior, key.cstring, key.clen, val)

proc nimSetMetadataGlobal*(
  val: ValueRef, kindID: cuint, node: ValueRef
) {.importc: "LLVMNimSetMetadataGlobal".}

proc nimLLDLinkElf*(
  argv: cstringArray, argc: csize_t
): bool {.importc: "LLVMNimLLDLinkElf".}

proc nimLLDLinkCoff*(
  argv: cstringArray, argc: csize_t
): bool {.importc: "LLVMNimLLDLinkCoff".}

proc nimLLDLinkCoff*(args: openArray[string]): bool =
  let argv = allocCStringArray(args)
  defer:
    deallocCStringArray(argv)

  nimLLDLinkCoff(argv, args.len.csize_t)

proc nimLLDLinkElf*(args: openArray[string]): bool =
  let argv = allocCStringArray(args)
  defer:
    deallocCStringArray(argv)

  nimLLDLinkElf(argv, args.len.csize_t)

proc nimLLDLinkWasm*(
  argv: cstringArray, argc: csize_t
): bool {.importc: "LLVMNimLLDLinkWasm".}

proc nimLLDLinkWasm*(args: openArray[string]): bool =
  let argv = allocCStringArray(args)
  defer:
    deallocCStringArray(argv)

  nimLLDLinkWasm(argv, args.len.csize_t)

proc nimLLDLinkMingw*(
  argv: cstringArray, argc: csize_t
): bool {.importc: "LLVMNimLLDLinkMingw".}

proc nimLLDLinkMingw*(args: openArray[string]): bool =
  let argv = allocCStringArray(args)
  defer:
    deallocCStringArray(argv)

  nimLLDLinkMingw(argv, args.len.csize_t)

proc nimCreateTargetMachine*(
  t: TargetRef,
  triple: cstring,
  level: CodeGenOptLevel,
  reloc: RelocMode,
  codeModel: CodeModel,
): TargetMachineRef {.importc: "LLVMNimCreateTargetMachine".}

proc nimSetFunctionAttributes*(F: ValueRef) {.importc: "LLVMNimSetFunctionAttributes".}

proc nimSetFuncletBundle*(
  call: ValueRef, pad: ValueRef
): ValueRef {.importc: "LLVMNimSetFuncletBundle".}

proc nimRunWinEHPassDemoteCatchSwitch*(
  m: ModuleRef
) {.importc: "LLVMNimRunWinEHPassDemoteCatchSwitch".}

proc nimWriteLTBitcodeToFile*(
  m: ModuleRef, path: cstring
): cint {.importc: "LLVMNimWriteLTBitcodeToFile".}

# A few helpers to make things more smooth

proc `$`*(v: ValueRef): string =
  let tmp = v.printValueToString()
  result = $tmp
  disposeMessage(tmp)

proc `$`*(v: TypeRef): string =
  let tmp = v.printTypeToString()
  result = $tmp
  disposeMessage(tmp)

const
  False*: Bool = 0
  True*: Bool = 1

  AllocFnKindAlloc* = 0x01'u64
  AllocFnKindRealloc* = 0x02'u64
  AllocFnKindFree* = 0x04'u64
  AllocFnKindUninitialized* = 0x08'u64
  AllocFnKindZeroed* = 0x10'u64
  AllocFnKindAligned* = 0x20'u64

template checkErr(body: untyped) =
  var err: cstring
  let e {.inject.} = cast[cstringArray](addr(err))
  let res = body
  if res != 0:
    echo err
    quit 1

proc createMemoryBufferWithContentsOfFile(file: string): MemoryBufferRef =
  checkErr:
    createMemoryBufferWithContentsOfFile(file, addr(result), e)

proc parseIRInContext*(contextRef: ContextRef, file: string): ModuleRef =
  let mb = createMemoryBufferWithContentsOfFile(file)

  checkErr:
    parseIRInContext(contextRef, mb, addr(result), e)

proc getOrInsertFunction*(m: ModuleRef, name: cstring, functionTy: TypeRef): ValueRef =
  result = m.getNamedFunction(name)
  if result == nil:
    result = m.addFunction(name, functionTy)

iterator params*(fn: ValueRef): ValueRef =
  var it = fn.getFirstParam()
  while it != nil:
    yield it
    it = it.getNextParam()

# openArray -> pointer + len
template asRaw(arr: untyped, body: untyped): untyped =
  var s = @arr
  let n {.inject.} = s.len.cuint
  let p {.inject.} =
    if s.len > 0:
      addr(s[0])
    else:
      nil
  body

func toBool*(b: bool): llvm.Bool =
  if b: llvm.True else: llvm.False

proc functionType*(
    returnType: TypeRef, paramTypes: openArray[TypeRef], isVarArg = false
): TypeRef =
  asRaw(paramTypes, functionType(returnType, p, n, isVarArg.toBool()))

proc getParamTypes*(functionTy: TypeRef): seq[TypeRef] =
  result = newSeq[TypeRef](functionTy.countParamTypes())
  if result.len > 0:
    functionTy.getParamTypes(addr(result[0]))

proc structTypeInContext*(
    c: ContextRef, elementTypes: openArray[TypeRef], packed = false
): TypeRef =
  asRaw(elementTypes, structTypeInContext(c, p, n, packed.toBool()))

proc structSetBody*(
    structTy: TypeRef, elementTypes: openArray[TypeRef], packed = false
) =
  asRaw(elementTypes, structSetBody(structTy, p, n, packed.toBool()))

proc getStructElementTypes*(structTy: TypeRef): seq[TypeRef] =
  result = newSeq[TypeRef](structTy.countStructElementTypes())
  if result.len > 0:
    structTy.getStructElementTypes(addr(result[0]))

proc pointerType*(elementType: TypeRef): TypeRef =
  pointerType(elementType, 0)

proc constStringInContext*(
    c: ContextRef, s: string, dontNullTerminate = false
): ValueRef =
  constStringInContext(c, s, s.len.cuint, dontNullTerminate.toBool())

proc constStructInContext*(
    c: ContextRef, constantVals: openArray[ValueRef], packed = false
): ValueRef =
  asRaw(constantVals, constStructInContext(c, p, n, packed.toBool()))

proc constArray*(t: TypeRef, constantVals: openArray[ValueRef]): ValueRef =
  asRaw(constantVals, constArray(t, p, n))

proc constNamedStruct*(structTy: TypeRef, constantVals: openArray[ValueRef]): ValueRef =
  asRaw(constantVals, constNamedStruct(structTy, p, n))

proc constGEP2*(
    ty: TypeRef, constantVal: ValueRef, constantIndices: openArray[ValueRef]
): ValueRef =
  asRaw(constantIndices, constGEP2(ty, constantVal, p, n))

proc addIncoming*(
    phiNode: ValueRef,
    incomingValues: openArray[ValueRef],
    incomingBlocks: openArray[BasicBlockRef],
) =
  var s0 = @incomingValues
  let n0 = s0.len.cuint
  let p0 =
    if s0.len > 0:
      addr(s0[0])
    else:
      nil
  var s1 = @incomingBlocks
  let p1 =
    if s1.len > 0:
      addr(s1[0])
    else:
      nil
  addIncoming(phiNode, p0, p1, n0)

proc buildGEP2*(
    b: BuilderRef,
    ty: TypeRef,
    pointer: ValueRef,
    indices: openArray[ValueRef],
    name: cstring,
): ValueRef =
  asRaw(indices, buildGEP2(b, ty, pointer, p, n, name))

proc buildInBoundsGEP2*(
    b: BuilderRef,
    ty: TypeRef,
    pointer: ValueRef,
    indices: openArray[ValueRef],
    name: cstring,
): ValueRef =
  asRaw(indices, buildInBoundsGEP2(b, ty, pointer, p, n, name))

proc buildCall2*(
    b: BuilderRef, ty: TypeRef, fn: ValueRef, args: openArray[ValueRef], name: cstring
): ValueRef =
  asRaw(args, buildCall2(b, ty, fn, p, n, name))

proc buildInvoke2*(
    b: BuilderRef,
    ty: TypeRef,
    fn: ValueRef,
    args: openArray[ValueRef],
    then: BasicBlockRef,
    catch: BasicBlockRef,
    name: cstring = "",
): ValueRef =
  asRaw(args, buildInvoke2(b, ty, fn, p, n, then, catch, name))

proc diBuilderCreateFile*(
    builder: DIBuilderRef, filename: string, directory: string
): MetadataRef =
  diBuilderCreateFile(
    builder, filename.cstring, filename.len.csize_t, directory.cstring,
    directory.len.csize_t,
  )

template getEnumAttrKind(x: untyped): untyped =
  getEnumAttributeKindForName(x, x.len)

let
  attrNoReturn* = getEnumAttrKind("noreturn")
  attrNoInline* = getEnumAttrKind("noinline")
  attrNoUnwind* = getEnumAttrKind("nounwind")
  attrCold* = getEnumAttrKind("cold")
  attrAllockind* = getEnumAttrKind("allockind")
  attrAllocsize* = getEnumAttrKind("allocsize")
  attrAllocptr* = getEnumAttrKind("allocptr")
  attrAllocalign* = getEnumAttrKind("allocalign")
  attrAlign* = getEnumAttrKind("align")
  attrNonnull* = getEnumAttrKind("nonnull")
  attrNoalias* = getEnumAttrKind("noalias")
  attrOptsize* = getEnumAttrKind("optsize")

proc addFuncAttribute*(f: ValueRef, v: AttributeRef) =
  addAttributeAtIndex(f, cast[AttributeIndex](AttributeFunctionIndex), v)

proc getMDKindIDInContext*(c: ContextRef, name: string): cuint =
  getMDKindIDInContext(c, name.cstring, name.len.cuint)

proc createStringAttribute*(c: ContextRef, k, v: string): AttributeRef =
  createStringAttribute(c, k.cstring, k.len.cuint, v.cstring, v.len.cuint)

proc appendBasicBlockInContext*(
    b: BuilderRef, c: ContextRef, name: cstring
): BasicBlockRef =
  let
    pre = b.getInsertBlock()
    f = pre.getBasicBlockParent()
  appendBasicBlockInContext(c, f, name)

proc normalizeTargetTriple*(s: string): string =
  let tmp = normalizeTargetTriple(cstring(s))
  result = $tmp
  disposeMessage(tmp)

proc triple*(tm: TargetMachineRef): string =
  let tmp = getTargetMachineTriple(tm)
  result = $tmp
  disposeMessage(tmp)

include clang/clang_c

# Clang C++ bridge bindings (from wrapper.cc)
proc clangMain*(
  argc: cint, argv: cstringArray
): cint {.importc: "LLVMNimClangMain", dynlib: CLangLib.}

proc clangMain*(args: openArray[string]): cint =
  let argv = allocCStringArray(args)
  defer:
    deallocCStringArray(argv)

  clangMain(cint args.len, argv)
