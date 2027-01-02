# nlvm - llvm IR generator for Nim
# Copyright (c) Jacek Sieka 2016-2023
# See the LICENSE file for license info (doh!)

import
  std/[algorithm, dynlib, os, strutils, sequtils, sets, tables],
  compiler/[
    aliases, ast, astalgo, astmsgs, bitsets, cgmeth, extccomp, idents, itemids,
    injectdestructors, lineinfos, lowerings, magicsys, mangleutils, modulegraphs, msgs,
    nimsets, options, passes, pathutils, platform, ropes, semparallel, sighashes, spawn,
    transf, trees, types, wordrecg,
  ],
  llvm/llvm,
  llpassman,
  lllink,
  llplatform,
  ../lib/nim/dist/checksums/src/checksums/md5

type
  SectionKind = enum
    secAlloca # Local stack allocations (see localAlloca)
    secArgs # Function argument initialization
    secPreinit # Globals initialization in main
    secLastPreinit
    secBody # User code
    secLastBody # Last piece of body code that was written
    secReturn # Final ret instruction

  LLBlock = ref object
    n: PNode
    exit: llvm.BasicBlockRef
    goto: llvm.ValueRef
    nestedTryStmts: int
    isLoop: bool

  LLEhEntry =
    tuple[
      n: PNode,
      inExcept: bool,
      inFin: bool,
      tryPad: llvm.BasicBlockRef,
      excPad: llvm.BasicBlockRef,
      cmps: llvm.BasicBlockRef,
    ]

  LLFunc = ref object
    f: llvm.ValueRef
    sym: PSym
    blocks: seq[LLBlock]
    options: TOptions
    nestedTryStmts: seq[LLEhEntry]
    withinLoop: int
    clenv: llvm.ValueRef
    envSym: PSym # hidden `:envP` closure-env param of this routine, if any
    ds: llvm.MetadataRef
    breakIdx: int
    sections: array[SectionKind, llvm.BasicBlockRef]
    unreachableBlock: llvm.BasicBlockRef
    deadBlocks: seq[llvm.BasicBlockRef]
    landingRes: llvm.ValueRef
    resumeBlock: llvm.BasicBlockRef
    inUncheckedAssignSection: int # Counter for cast(uncheckedAssign) blocks
    # WebAssembly funclet EH: the funclet pad (catchpad/cleanuppad token) of
    # the region currently being generated in this function; nil when not
    # inside a funclet region. Calls made while this is set get a `"funclet"`
    # operand bundle pointing at it (required by the wasm EH pipeline). Kept
    # per function: generating a nested body switches `g.f`, so a caller's
    # pad can never leak into a callee's IR (a cross-function funclet bundle
    # would be invalid).
    funcletPad: llvm.ValueRef

  LLModule = ref object of PPassContext
    ## One LLModule per .nim file (module)
    ## Notably though, we don't create an LLVM module per nim module - instead,
    ## everything is dumped one giant thing and compiled as if by LTO
    g: LLGen

    sym: PSym # The symbol given in myOpen corresponding to the module

  LLGen = ref object of RootObj ## One LLGen per compile / project
    graph: ModuleGraph
    lc: llvm.ContextRef
    m: llvm.ModuleRef
    tm: llvm.TargetMachineRef
    b: llvm.BuilderRef
    d: llvm.DIBuilderRef
    idgen: IdGenerator

    init: LLFunc
    f: LLFunc
    mainProc: PSym # The main module's `main` proc, called from the entry point

    # Cached types
    primitives: array[TTypeKind, llvm.TypeRef]
    cintTy: llvm.TypeRef
    csizetTy: llvm.TypeRef
    closureTy: llvm.TypeRef
    stringTy: llvm.TypeRef
    genericSeqTy: llvm.TypeRef

    strLitFlag: int64 # 1 shl (sizeof(int)*8 - 2) (for target!)

    gep0: llvm.ValueRef
    gep1: llvm.ValueRef
    ni0: llvm.ValueRef
    nb: array[bool, llvm.ValueRef]
    nullPtr: llvm.ValueRef

    attrNoInline: AttributeRef
    attrNoReturn: AttributeRef
    attrNoUnwind: AttributeRef
    attrFPAll: AttributeRef
    attrCold: AttributeRef
    attrNonnull: AttributeRef
    attrNoalias: AttributeRef
    attrOptsize: AttributeRef

    symbols: Table[int, LLValue]
    gmarkers: Table[int, llvm.ValueRef]
    markers: Table[SigHash, llvm.ValueRef]
    nodeInfos: Table[SigHash, llvm.ValueRef]
    typeInfos: Table[SigHash, llvm.ValueRef]
    typeInfosV2: Table[SigHash, llvm.ValueRef]
    discTables: Table[int, llvm.ValueRef]
    types: Table[SigHash, llvm.TypeRef]
    opaques: Table[SigHash, llvm.TypeRef]
      ## `object` types that have not yet had their fields assigned
    cstrings: Table[string, llvm.ValueRef]
    strings: Table[string, llvm.ValueRef]
    resets: Table[SigHash, llvm.ValueRef]
    assigns: Table[SigHash, llvm.ValueRef]

    depth: int

    registrar: LLFunc

    module: LLModule

    modules: seq[LLModule] # modules in position order
    inits: seq[llvm.ValueRef] # init functions that main should call

    dynlibLibs: Table[string, seq[tuple[name: string, global: llvm.ValueRef]]]
      # lib path -> sym/global

    markerBody: seq[tuple[v: llvm.ValueRef, typ: PType]] # Markers looking for a body
    forwardedProcs: seq[PSym] # Proc's looking for a body
    gcRoots: seq[tuple[sym: PSym, v: llvm.ValueRef]] # gcRoots looking for registration

    sigConflicts: CountTable[SigHash]

    nimStringV2Sym: PSym ## Cached `NimStringV2` type sym (see isNimStringV2Type)

    # Debug stuff
    dfiles: Table[int, llvm.MetadataRef]
    dtypes: array[TTypeKind, llvm.MetadataRef]
    dstructs: Table[SigHash, llvm.MetadataRef]

    # Compile unit
    dcu: llvm.MetadataRef
    dbgKind: cuint

    # target specific stuff
    tgtExportLinkage: llvm.Linkage

    # Exception handling
    personalityFn: llvm.ValueRef
    landingPadTy: llvm.TypeRef

    # WebAssembly funclet EH
    wasmGetExceptionFn: llvm.ValueRef
    wasmPersonalityFn: llvm.ValueRef

    lto: LtoKind

    orc: OrcLLJITRef
    done: HashSet[int] ## Symbols that we have emitted a definition for
    round: int

    mangledPrcs*: HashSet[string]

    systemDone: bool

    ctors: seq[llvm.ValueRef] # llvm.global_ctors
    used: seq[llvm.ValueRef] # llvm.used

  LLValue = object
    v: llvm.ValueRef
    lode: PNode # Origin node of this value
    storage: TStorageLoc
    temp: bool
      # The location is a fresh compiler temporary (the C backend's
      # `locTemp`): it cannot alias call arguments, so the NRVO check
      # in genCall may skip the aliasing analysis

  # Same as cgen, for easier genAssignment comparison
  TAssignmentFlag = enum
    needToCopy
    needToCopySinkParam

  TAssignmentFlags = set[TAssignmentFlag]

  FieldPath = tuple[n: PNode, structTy: llvm.TypeRef, index: int, fieldTy: llvm.TypeRef]

  FieldMapper = object
    ## Helper for mapping object field entries to LLVM struct elements
    ## inserting padding where needed for proper alignment - the construct
    ## depends on iterating over the nodes of the object definition in the
    ## same order every time
    packed: bool
    element: int
    offset: int
    maxSize: int
    maxAlign: int

template config(g: LLGen): untyped =
  g.graph.config

template fileInfos(g: LLGen): untyped =
  g.config.m.fileInfos

template ptrBits(g: LLGen): untyped =
  g.m.getModuleDataLayout().pointerSize() * 8

# Helpers
proc llPassAsPtr(g: LLGen, s: PSym, retType: PType): bool
proc llType(g: LLGen, typ: PType, deep = true): llvm.TypeRef
proc llStorageType(g: LLGen, typ: PType): llvm.TypeRef
proc buildTruncOrExt(
  g: LLGen, v: llvm.ValueRef, nt: llvm.TypeRef, unsigned: bool
): llvm.ValueRef

proc preCast(
  g: LLGen, unsigned: bool, ax: llvm.ValueRef, t: PType, lt: llvm.TypeRef = nil
): llvm.ValueRef

proc llStructType(g: LLGen, typ: PType, deep: bool): llvm.TypeRef
proc llGenericSeqType(g: LLGen): llvm.TypeRef
proc llOpenArrayType(g: LLGen): llvm.TypeRef
proc llClosureType(g: LLGen): llvm.TypeRef
proc llSeqPayloadType(g: LLGen, typ: PType): llvm.TypeRef
proc fieldIndex(g: LLGen, typ: PType, sym: PSym, matchByName = false): seq[FieldPath]
proc callMemset(g: LLGen, tgt, v, len: llvm.ValueRef)
proc callCompilerProc(
  g: LLGen,
  name: string,
  args: openArray[llvm.ValueRef],
  noInvoke = false,
  noReturn = false,
): llvm.ValueRef

proc genFunction(g: LLGen, s: PSym): LLValue
proc genFunctionWithBody(g: LLGen, s: PSym): LLValue
proc genRefAssign(g: LLGen, dest: LLValue, src: llvm.ValueRef)
proc genAssignment(g: LLGen, dest, src: LLValue, typ: PType, flags: TAssignmentFlags)
# Magic expressions
proc genMagicLength(g: LLGen, n: PNode): LLValue

# Node handling
proc genNode(
  g: LLGen, n: PNode, load: bool = false, dest = LLValue(), prepareMutation = false
): LLValue {.discardable.}

proc genAsgnNode(g: LLGen, n: PNode, typ: PType, dest: LLValue): LLValue

proc deepTyp(n: PNode): PType =
  if n.typ != nil:
    n.typ
  elif n.kind in {
    nkTryStmt, nkHiddenTryStmt, nkIfStmt, nkCaseStmt, nkIfExpr, nkElifBranch, nkElifExpr
  }:
    n[0].deepTyp
  elif n.kind in {nkStmtListExpr}:
    n.lastSon.deepTyp
  else:
    nil

proc nn(g: LLGen, s: string, li: TLineInfo): string =
  # later on, we'll just return an empty string here
  let
    fi = int(li.fileIndex)
    fn =
      if fi >= 0 and fi < g.fileInfos.len:
        "." & g.fileInfos[fi].shortName
      else:
        ""
    ln =
      if li.line >= 0.uint16:
        "." & $li.line
      else:
        ""
    col =
      if li.col >= 0:
        "." & $li.col
      else:
        ""

  s & fn & ln & col

proc nn(g: LLGen, s: string): string =
  s

proc nn(g: LLGen, s: string, n: PNode): string =
  if n == nil:
    g.nn(s)
  else:
    g.nn(s, n.info)

proc nn(g: LLGen, s: string, sym: PSym): string =
  if sym == nil:
    g.nn(s)
  else:
    g.nn(s, sym.info)

proc nn(s: string, v: llvm.ValueRef): string =
  var vn = v.getValueName()
  if vn == nil or vn.len == 0:
    s
  else:
    s & "." & $vn

template nn(g: LLGen, s: string, v: llvm.ValueRef): string = # for convenience
  nn(s, v)

proc nn(g: LLGen, s: string, v: LLValue): string =
  g.nn(s, v.v)

template ptrTy(g: LLGen): llvm.TypeRef =
  g.lc.pointerTypeInContext(0)

template voidTy(g: LLGen): llvm.TypeRef =
  g.lc.voidTypeInContext()

template intTy(g: LLGen): llvm.TypeRef =
  g.primitives[tyInt]

template int1Ty(g: LLGen): llvm.TypeRef =
  g.lc.int1TypeInContext()

template int8Ty(g: LLGen): llvm.TypeRef =
  g.lc.int8TypeInContext()

template int32Ty(g: LLGen): llvm.TypeRef =
  g.lc.int32TypeInContext()

template int64Ty(g: LLGen): llvm.TypeRef =
  g.lc.int64TypeInContext()

template interactive(g: LLGen): bool =
  g.orc != nil

template defaultFunctionLinkage(g: LLGen): Linkage =
  # In interactive mode, we use linkonce linkage to allow sharing
  # implementations as we'll pass the code to ORC in several LLVM modules
  if g.interactive: LinkOnceAnyLinkage else: InternalLinkage

template defaultGlobalLinkage(g: LLGen): Linkage =
  if g.interactive: LinkOnceAnyLinkage else: PrivateLinkage

proc newLLFunc(g: LLGen, f: llvm.ValueRef, sym: PSym): LLFunc =
  LLFunc(f: f, sym: sym, options: if sym != nil: sym.options else: g.config.options)

func pad(e: LLEhEntry): llvm.BasicBlockRef =
  if e.inExcept: e.excPad else: e.tryPad

proc startBlock(f: LLFunc, n: PNode, exit: llvm.BasicBlockRef): int =
  result = f.blocks.len
  f.blocks.add(LLBlock(n: n, exit: exit, nestedTryStmts: f.nestedTryStmts.len))

proc endBlock(f: LLFunc): LLBlock {.discardable.} =
  f.blocks.pop

proc section(g: LLGen, llf: LLFunc, sk: SectionKind): llvm.BasicBlockRef =
  if llf.sections[sk] == nil:
    llf.sections[sk] = appendBasicBlockInContext(g.lc, llf.f, g.nn($sk))
  llf.sections[sk]

proc moveToEnd(b: llvm.BuilderRef, bl: llvm.BasicBlockRef) =
  bl.moveBasicBlockAfter(b.getInsertBlock().getBasicBlockParent().getLastBasicBlock())

proc positionAndMoveToEnd(b: llvm.BuilderRef, bl: llvm.BasicBlockRef) =
  b.moveToEnd(bl)
  b.positionBuilderAtEnd(bl)

template withBlock(g: LLGen, bb: llvm.BasicBlockRef, body: untyped) =
  block:
    let b = g.b
    let pre = b.getInsertBlock()
    let db = b.getCurrentDebugLocation2()
    b.positionBuilderAtEnd(bb)
    body
    b.positionBuilderAtEnd(pre)
    if optCDebug in g.config.globalOptions:
      b.setCurrentDebugLocation2(db)

template withFunc(g: LLGen, llf: LLFunc, body: untyped) =
  block:
    let f = g.f
    g.f = llf
    let db = g.b.getCurrentDebugLocation2()
    g.b.setCurrentDebugLocation2(nil)
    body
    g.f = f
    if optCDebug in g.config.globalOptions:
      g.b.setCurrentDebugLocation2(db)

template withNoDebugLoc(g: LLGen, body: untyped) =
  ## Emit `body` with no debug location attached. Used for zero-
  ## initialization scaffolding (see `initLocalVar`): the stores are
  ## emitted ahead of the assignment they prepare for (the sem pass
  ## reorders declarations), so attributing them to the `let`/`var`
  ## line makes breakpoints land on the zeroing, before the value
  ## exists. Restores the previous location afterwards.
  block:
    let db = g.b.getCurrentDebugLocation2()
    g.b.setCurrentDebugLocation2(nil)
    body
    if optCDebug in g.config.globalOptions:
      g.b.setCurrentDebugLocation2(db)

template withModule(g: LLGen, llm: LLModule, body: untyped) =
  block:
    let f = g.module
    g.module = llm
    body
    g.module = f

template withNotNil(g: LLGen, v: llvm.ValueRef, body: untyped) =
  let
    notnil = g.b.appendBasicBlockInContext(g.lc, g.nn("nilcheck.notnil", v))
    done = g.b.appendBasicBlockInContext(g.lc, g.nn("nilcheck.done", v))

  # nil check
  let cond =
    g.b.buildICmp(llvm.IntEQ, v, v.typeOfX().constNull(), g.nn("nilcheck.isnil", v))

  discard g.b.buildCondBr(cond, done, notnil)

  g.b.positionBuilderAtEnd(notnil)

  body

  discard g.b.buildBr(done)

  g.b.positionBuilderAtEnd(done)

template withNotNilOrNull(
    g: LLGen, v: llvm.ValueRef, nullTyp: llvm.TypeRef, body: untyped
): llvm.ValueRef =
  # Fast path for trivial cases
  if v.isNull() > 0:
    nullTyp.constNull()
  else:
    let
      pre = g.b.getInsertBlock()
      lload = g.b.appendBasicBlockInContext(g.lc, g.nn("nilcheck.notnil", v))
      ldone = g.b.appendBasicBlockInContext(g.lc, g.nn("nilcheck.done", v))

    # nil check
    let cond =
      g.b.buildICmp(llvm.IntEQ, v, v.typeOfX().constNull(), g.nn("nilcheck.isnil", v))

    discard g.b.buildCondBr(cond, ldone, lload)

    # run body if v is not nil
    g.b.positionBuilderAtEnd(lload)
    let
      v1 = body
      v1src = g.b.getInsertBlock()
    discard g.b.buildBr(ldone)

    g.b.positionBuilderAtEnd(ldone)

    # body or default
    let phi = g.b.buildPHI(v1.typeOfX(), g.nn("nilcheck.phi", v))

    phi.addIncoming([v1.typeOfX().constNull(), v1], [pre, v1src])
    phi

proc getBestSize(g: LLGen, typ: PType, ty: llvm.TypeRef): int =
  ## Nim can't compute size of C-derived structs properly so we make a guess
  ## which mostly works but might end up being wrong leading to memory
  ## corruption
  let v = g.config.getSize(typ).int
  if v == szUnknownSize:
    let dl = g.m.getModuleDataLayout()
    dl.aBISizeOfType(ty).int
  else:
    v

proc getBestAlign(g: LLGen, typ: PType, ty: llvm.TypeRef): int =
  let v = g.config.getAlign(typ).int
  if v == szUnknownSize:
    let dl = g.m.getModuleDataLayout()
    dl.aBIAlignmentOfType(ty).int
  else:
    v

proc localAlloca(g: LLGen, ty: llvm.TypeRef, name: string): llvm.ValueRef =
  # alloca will allocate memory on the stack that will be released at function
  # exit - thus for a variable local to a loop we would actually be creating a
  # new location for every iteration. Thus, we make space for all locals at
  # the start of the function.
  # This also helps with another degenerate case:
  # in a moment of truimph, code like `if a and (let m = 1; m != 1): ...` was
  # allowed, creating a problematic scope for m - it should ideally only exist
  # when a is true, but by putting it at the entry, it lives through the
  # the expression (with an undef value until the right branch is taken)

  var v: llvm.ValueRef
  g.withBlock(g.section(g.f, secAlloca)):
    v = g.b.buildAlloca(ty, name)
  v

template withLoop(g: LLGen, size: llvm.ValueRef, name: string, body: untyped) =
  let
    cnt = g.localAlloca(g.intTy, g.nn(name & ".cnt"))
    lcmp = g.b.appendBasicBlockInContext(g.lc, g.nn(name & ".cmp"))
    lbody = g.b.appendBasicBlockInContext(g.lc, g.nn(name & ".body"))
    ldone = g.b.appendBasicBlockInContext(g.lc, g.nn(name & ".done"))

  discard g.buildStore(g.constNimInt(0), cnt)

  # jump to comparison
  discard g.b.buildBr(lcmp)

  # check index
  g.b.positionBuilderAtEnd(lcmp)
  let
    i {.inject.} = g.buildLoad2(cnt.getAllocatedType(), cnt)
    cond = g.b.buildICmp(llvm.IntULT, i, size, g.nn(name & ".cond"))

  discard g.b.buildCondBr(cond, lbody, ldone)

  # loop body
  g.b.positionBuilderAtEnd(lbody)

  body

  # back to comparison
  let cn = g.b.buildAdd(i, g.constNimInt(1), g.nn(name & ".add"))
  discard g.buildStore(cn, cnt)
  discard g.b.buildBr(lcmp)

  # continue at the end
  g.b.positionAndMoveToEnd(ldone)

proc addPrivateConstant(m: ModuleRef, ty: llvm.TypeRef, name: cstring): llvm.ValueRef =
  result = m.addGlobal(ty, name)
  result.setGlobalConstant(llvm.True)
  # TODO when enabled, ptr equality checks (for example in isObj) get
  #      optimized away - need to consider when it's safe
  # result.setUnnamedAddr(llvm.True)
  result.setLinkage(llvm.PrivateLinkage)

proc addPrivateConstant(m: ModuleRef, v: llvm.ValueRef, name: cstring): llvm.ValueRef =
  result = m.addPrivateConstant(v.typeOfX(), name)
  result.setInitializer(v)

# from c gen
proc fillLoc(a: var TLoc, k: TLocKind, lode: PNode, s: TStorageLoc) =
  # fills the loc if it is not already initialized
  if a.k == locNone:
    a.k = k
    a.lode = lode
    a.storage = s

proc fillLocOf(sym: PSym, k: TLocKind, lode: PNode, s: TStorageLoc) =
  var l = sym.loc
  fillLoc(l, k, lode, s)
  sym.loc = l

proc encodeName(name: string): string =
  result = mangle(name)
  result = $result.len & result

proc makeUnique(g: LLGen, s: PSym, name: string = ""): string =
  result = if name == "": s.name.s else: name
  result.add "__"
  result.add g.graph.ifaces[s.itemId.module].uniqueName
  result.add "_u"
  result.add $s.itemId.item

proc encodeSym(g: LLGen, s: PSym, makeUnique: bool = false): string =
  #Module::Type
  var name = s.name.s
  if makeUnique:
    name = makeUnique(g, s, name)
  "N" & encodeName(s.skipGenericOwner.name.s) & encodeName(name) & "E"

proc encodeType(g: LLGen, t: PType): string =
  result = ""
  var kindName = ($t.kind)[2 ..^ 1]
  kindName[0] = toLower($kindName[0])[0]
  case t.kind
  of tyObject, tyEnum, tyDistinct, tyUserTypeClass, tyGenericParam:
    result = encodeSym(g, t.sym)
  of tyGenericInst, tyUserTypeClassInst, tyGenericBody:
    result = encodeName(t[0].sym.name.s)
    result.add "I"
    for i in 1 ..< t.len - 1:
      result.add encodeType(g, t[i])
    result.add "E"
  of tySequence, tyOpenArray, tyArray, tyVarargs, tyTuple, tyProc, tySet, tyTypeDesc,
      tyPtr, tyRef, tyVar, tyLent, tySink, tyStatic, tyUncheckedArray, tyOr, tyAnd,
      tyBuiltInTypeClass:
    result =
      case t.kind
      of tySequence:
        encodeName("seq")
      else:
        encodeName(kindName)
    result.add "I"
    for i in 0 ..< t.len:
      let s = t[i]
      if s.isNil:
        continue
      result.add encodeType(g, s)
    result.add "E"
  of tyRange:
    var val = "range_"
    if t.n[0].typ.kind in {tyFloat .. tyFloat128}:
      val.addFloat t.n[0].floatVal
      val.add "_"
      val.addFloat t.n[1].floatVal
    else:
      val.add $t.n[0].intVal & "_" & $t.n[1].intVal
    result = encodeName(val)
  of tyString .. tyUInt64,
      tyPointer,
      tyBool,
      tyChar,
      tyVoid,
      tyAnything,
      tyNil,
      tyEmpty,
      tyNone,
      tyUntyped:
    result = encodeName(kindName)
  of tyAlias, tyInferred, tyOwned:
    result = encodeType(g, t.elementType)
  else:
    assert false, "encodeType " & $t.kind

proc mangleProc(g: LLGen, s: PSym, makeUnique: bool): string =
  result = "_Z" # Common prefix in Itanium ABI
  result.add encodeSym(g, s, makeUnique)
  if s.typ.len > 1: #we dont care about the return param
    for i in 1 ..< s.typ.len:
      if s.typ[i].isNil:
        continue
      result.add encodeType(g, s.typ[i])

  if result in g.mangledPrcs:
    result = mangleProc(g, s, true)
  else:
    g.mangledPrcs.incl(result)

proc llName(g: LLGen, s: PSym): string =
  if s.loc.snippet == "":
    if s.kind in routineKinds:
      result = mangleProc(g, s, false)
    else:
      result = s.name.s.mangle.rope
      result.add mangleProcNameExt(g.graph, s)

    var sl = s.loc
    sl.snippet = result
    s.loc = sl
  else:
    result = s.loc.snippet

  # NCSTRING is a char*, so functions that return const char* need this ugly
  # cast in their importc to be rid of the const.. *sigh*
  if result.startsWith("(char*)"):
    result = result[7 ..^ 1]
  elif result.startsWith("(char *)"):
    result = result[8 ..^ 1]

const irrelevantForBackend = {
  tyGenericBody, tyGenericInst, tyGenericInvocation, tyDistinct, tyRange, tyStatic,
  tyAlias, tySink, tyInferred, tyOwned,
}

proc assignCopy(sym: PSym): set[TAssignmentFlag] =
  if lfNoDeepCopy in sym.loc.flags:
    {}
  else:
    {needToCopy}

proc typeName(typ: PType, result: var Rope) =
  let typ = typ.skipTypes(irrelevantForBackend)
  result.add $typ.kind
  if typ.sym != nil and typ.kind in {tyObject, tyEnum}:
    result.add "_"
    result.add typ.sym.name.s.mangle

proc supportsCopyMem(typ: PType): bool =
  not (containsGarbageCollectedRef(typ) or hasDestructor(typ))

template hasMTypeField(typ: PType): bool =
  # Check if this object type specifically has a type info field - does not
  # consider base types
  assert typ.kind == tyObject
  not typ.lacksMTypeField()

proc llName(g: LLGen, typ: PType, sig: SigHash): string =
  # getTypeName from ccgtypes.nim
  var t = typ
  while true:
    if t.sym != nil and {sfImportc, sfExportc} * t.sym.flags != {}:
      return t.sym.loc.snippet

    if t.kind in irrelevantForBackend:
      t = t.skipModifier
    else:
      break
  let typ = if typ.kind in {tyAlias, tySink, tyOwned}: typ.elementType else: typ
  var l = typ.loc
  if l.snippet == "":
    typ.typeName(l.snippet)
    l.snippet.add $sig
    typ.loc = l
  else:
    when defined(debugSigHashes):
      # check consistency:
      var tn = newRopeAppender()
      typ.typeName(tn)
      assert(l.snippet == tn & $sig)
  result = l.snippet
  if result == "":
    internalError(g.config, "getTypeName: " & $typ.kind)

iterator procParams(typ: PType): PNode =
  for a in typ.n.sons[1 ..^ 1]:
    let param = a.sym
    if isCompileTimeOnly(param.typ):
      continue
    yield a

proc `$`(t: PType): string

proc `$`(n: PSym): string =
  if n == nil:
    return "PSym(nil)"
  let name =
    if n.loc.snippet == "":
      n.name.s
    else:
      $n.loc.snippet
  name & " " & $n.id & " " & $n.kind & " " & $n.magic & " " & $n.flags & " " &
    $n.loc.flags & " " & $n.info.line & " " & $n.typ & " " & $n.loc.flags

proc `$`(t: PType): string =
  if t == nil:
    return "PType(nil)"
  result = $t.kind & " " & $t.flags & " " & $t.id & " "
  if t.len > 0:
    result &= $t.len
  else:
    result &= "nil"
  result &= " "

  if t.sym != nil:
    result &= t.sym.name.s
  else:
    result &= "nil"

  if t.kind == tyProc:
    result &= " " & $t.callConv

  if t.n != nil:
    result &= " " & $t.n.kind

proc `$`(n: PNode): string =
  if n == nil:
    return "PNode(nil)"
  result = $n.kind & " "
  case n.kind
  of nkCharLit .. nkUInt64Lit:
    result &= $n.typ.kind & " " & $n.intVal
  of nkFloatLit .. nkFloat128Lit:
    result &= $n.typ.kind & " " & $n.floatVal
  of nkStrLit .. nkTripleStrLit:
    result &= n.strVal
  of nkSym:
    result &= $n.sym
  of nkIdent:
    result &= n.ident.s
  of nkProcDef, nkFuncDef:
    let s = n[namePos].sym
    result &= $s & " " & $n.len
  else:
    result &= $n.flags & " " & $n.len
    if n.typ != nil:
      result &= " " & $n.typ.kind

template p(t: string, n: PNode, depth: int) =
  if g.graph.config.verbosity == 2:
    echo(spaces(depth * 2), t, " ", n, " ", g.nn("", n.info))

template p(t: string, n: PType, depth: int) =
  if g.graph.config.verbosity == 2:
    echo(spaces(depth * 2), t, " ", n)

template p(t: string, n: PSym, depth: int) =
  if g.graph.config.verbosity == 2:
    echo(spaces(depth * 2), t, " ", n)

proc constInt(g: LLGen, bits: int64, v: SomeInteger): llvm.ValueRef =
  llvm.intTypeInContext(g.lc, bits.cuint).constInt(v.culonglong, llvm.False)

proc constInt1(g: LLGen, v: bool): llvm.ValueRef =
  g.int1Ty.constInt(v.culonglong, llvm.False)

proc constInt8(g: LLGen, v: int8): ValueRef =
  g.primitives[tyInt8].constInt(cast[uint8](v).culonglong, llvm.False)

proc constUInt8(g: LLGen, v: uint8): ValueRef =
  g.primitives[tyUInt8].constInt(v.culonglong, llvm.False)

proc constInt16(g: LLGen, v: int16): ValueRef =
  g.primitives[tyInt16].constInt(cast[uint16](v).culonglong, llvm.False)

proc constUInt32(g: LLGen, v: uint32): ValueRef =
  g.primitives[tyUInt32].constInt(v.culonglong, llvm.False)

proc constInt32(g: LLGen, v: int32): ValueRef =
  g.primitives[tyInt32].constInt(cast[uint32](v).culonglong, llvm.False)

proc constInt64(g: LLGen, v: int64): ValueRef =
  g.primitives[tyInt64].constInt(cast[uint64](v).culonglong, llvm.False)

proc constCInt(g: LLGen, val: cint): llvm.ValueRef =
  g.cintTy.constInt(cast[cuint](val).culonglong, llvm.False)

proc constNimInt(g: LLGen, val: int64): llvm.ValueRef =
  # int64 because we could compile 64-bit programs on 32-bit. The value is
  # truncated to the target's int width, so host-side sentinels like low(int)
  # (e.g. seqShallowFlag) map onto the target's low(int) bit pattern.
  let intBits = g.config.target.intSize * 8
  let v =
    if intBits >= 64:
      cast[uint64](val)
    else:
      cast[uint64](val) and ((1'u64 shl intBits) - 1)
  g.primitives[tyInt].constInt(v.culonglong, llvm.False)

proc constNimInt(g: LLGen, val: Int128): llvm.ValueRef =
  g.constNimInt(val.toInt64())

proc constStoreSize(g: LLGen, typ: llvm.TypeRef): llvm.ValueRef =
  let dl = g.m.getModuleDataLayout()
  g.constInt32(dl.storeSizeOfType(typ).int32)

proc isZero(v: llvm.ValueRef): bool =
  v.isConstant() == llvm.True and v.typeOfX().getTypeKind() == IntegerTypeKind and
    v.constIntGetZExtValue() == 0

# Int constant suitable for indexing into structs when doing GEP
# Has to be i32 per LLVM docs
proc constGEPIdx(g: LLGen, val: int): llvm.ValueRef =
  g.constInt32(val.int32)

proc toConstGEP(g: LLGen, v: llvm.ValueRef, path: openArray[FieldPath]): ValueRef =
  var ret = v
  for entry in path:
    ret = constGEP2(entry.structTy, ret, [g.gep0, g.constGEPIdx(entry.index)])
  ret

proc toGEP(
    g: LLGen, v: llvm.ValueRef, path: openArray[FieldPath], name: string
): ValueRef =
  var ret = v
  for entry in path:
    ret = g.b.buildStructGEP2(
      entry.structTy, ret, cuint entry.index, g.nn(name & ".f" & $entry.index, ret)
    )
  ret

proc constOffsetOf(g: LLGen, typ: PType, sym: PSym): llvm.ValueRef =
  let
    typ = typ.skipTypes(abstractPtrs)
    ty = g.llType(typ)
    gep = g.toConstGEP(ty.pointerType().constNull(), g.fieldIndex(typ, sym))
  constPtrToInt(gep, g.primitives[tyInt])

proc bitSetToWord(s: TBitSet, size: int): BiggestUInt =
  result = 0
  for j in 0 ..< size:
    if j < len(s):
      result = result or (BiggestUInt(s[j]) shl (j * 8))

proc constNimStringPayload(g: LLGen, val: string): llvm.ValueRef =
  let
    s = g.lc.constStringInContext(val)
    cap = g.constNimInt(val.len + g.strLitFlag)
  if optSeqDestructors in g.config.globalOptions:
    llvm.constStructInContext(g.lc, [cap, s])
  else:
    let
      ll = g.constNimInt(val.len)
      x = llvm.constNamedStruct(g.llGenericSeqType(), [ll, cap])
    llvm.constStructInContext(g.lc, [x, s])

proc simplifyStr(s: string): string =
  for c in s:
    if c in IdentChars:
      result.add c
    else:
      result.add '_'

    if result.len > 15:
      result.add ".."
      break

proc constCStringPtr(g: LLGen, val: string): llvm.ValueRef =
  g.cstrings.withValue(val, v):
    return v[]
  do:
    let init = g.lc.constStringInContext(val)
    let s = g.m.addPrivateConstant(init, g.nn(".cstr." & simplifyStr(val)))
    g.cstrings[val] = s
    return s

proc buildExtractValue(
    b: llvm.BuilderRef, v: LLValue, index: cuint, name: cstring
): LLValue =
  LLValue(v: b.buildExtractValue(v.v, index, name), lode: v.lode, storage: v.storage)

proc buildInboundsGEP2(
    b: llvm.BuilderRef,
    ty: llvm.TypeRef,
    v: LLValue,
    indices: openArray[ValueRef],
    name: cstring,
): LLValue =
  LLValue(
    v: b.buildInboundsGEP2(ty, v.v, indices, name), lode: v.lode, storage: v.storage
  )

proc buildStructGEP2(
    b: llvm.BuilderRef, ty: llvm.TypeRef, v: LLValue, index: cuint, name: cstring
): LLValue =
  LLValue(v: b.buildStructGEP2(ty, v.v, index, name), lode: v.lode, storage: v.storage)

proc buildNimSeqLenGEP(g: LLGen, s: llvm.ValueRef): llvm.ValueRef =
  g.b.buildStructGEP2(g.llGenericSeqType(), s, 0, g.nn("seq.len", s))

proc buildNimSeqCapGEP(g: LLGen, s: llvm.ValueRef): llvm.ValueRef =
  g.b.buildStructGEP2(g.llGenericSeqType(), s, 1, g.nn("seq.cap", s))

proc buildClosurePrcGEP(g: LLGen, s: llvm.ValueRef): llvm.ValueRef =
  g.b.buildStructGEP2(g.llClosureType(), s, 0, g.nn("ClP_0", s))

proc buildClosureEnvGEP(g: LLGen, s: llvm.ValueRef): llvm.ValueRef =
  g.b.buildStructGEP2(g.llClosureType(), s, 1, g.nn("ClE_0", s))

proc buildOpenArrayDataGEP(g: LLGen, s: llvm.ValueRef): llvm.ValueRef =
  g.b.buildStructGEP2(g.llOpenArrayType(), s, 0, g.nn("data", s))

proc buildOpenArrayLenGEP(g: LLGen, s: llvm.ValueRef): llvm.ValueRef =
  g.b.buildStructGEP2(g.llOpenArrayType(), s, 1, g.nn("len", s))

proc buildNimSeqDataGEP(
    g: LLGen, seqTy: llvm.TypeRef, s: llvm.ValueRef, idx: llvm.ValueRef = nil
): llvm.ValueRef =
  let idx = if idx == nil: g.gep0 else: idx
  if optSeqDestructors in g.config.globalOptions:
    let payload = g.b.buildExtractValue(s, 1, g.nn("payload", s))
    g.b.buildInboundsGEP2(seqTy, payload, [g.gep0, g.gep1, idx], g.nn("seq.data", s))
  else:
    g.b.buildInboundsGEP2(seqTy, s, [g.gep0, g.gep1, idx], g.nn("seq.data", s))

proc buildNimSeqDataGEP(
    g: LLGen, seqTy: llvm.TypeRef, s: LLValue, idx: llvm.ValueRef = nil
): LLValue =
  LLValue(
    v: g.buildNimSeqDataGEP(seqTy, s.v, idx),
    lode: s.lode,
    storage: if s.storage == OnStatic: OnStatic else: OnHeap,
  )

proc buildI1(g: LLGen, v: llvm.ValueRef): llvm.ValueRef =
  ## The single "any value -> i1" conversion: a nonzero test. i1 passes
  ## through. Used for conditions and for narrowing bool storage (i8) to
  ## a bool value, so every bool consumer sees one semantics (a stored
  ## byte of 2 is true, not truncated to false).
  if v.typeOfX() == g.int1Ty:
    v
  else:
    g.b.buildICmp(llvm.IntNE, v, v.typeOfX().constNull(), g.nn("i1", v))

proc isBoolType(typ: PType): bool =
  ## Underlying type is bool, through any wrapper (distinct, alias,
  ## var/lent/sink, range, ...). Callers that care whether the type is
  ## a pointer (var/lent) must check `typ.kind` first.
  typ != nil and typ.skipTypes(abstractVarRange + {tyLent}).kind == tyBool

proc isBoolValueType(typ: PType): bool =
  ## Bool passed/returned by value (i1), not a `var`/`lent` pointer to
  ## a bool (which is a pointer return, handled by llPassAsPtr).
  typ != nil and typ.kind notin {tyVar, tyLent} and isBoolType(typ)

proc toBoolVal(g: LLGen, v: llvm.ValueRef, typ: PType): llvm.ValueRef =
  ## Bool in any form (i1 value or i8 storage) -> i1 value. Non-bool
  ## types pass through unchanged, so callers may apply this
  ## unconditionally on a scalar of unknown kind. Gated on the PType,
  ## never on the LLVM width alone (i8 is also uint8/int8/char).
  if not isBoolType(typ):
    v
  else:
    g.buildI1(v)

proc toBoolStorage(g: LLGen, v: llvm.ValueRef, typ: PType): llvm.ValueRef =
  ## Bool value -> i8 storage form. i8 passes through, i1 is widened;
  ## other integer widths are truncated/extended unsigned. Non-bool
  ## types pass through unchanged. Gated on the PType, as above.
  if not isBoolType(typ):
    v
  elif v.typeOfX() == g.int8Ty:
    v
  elif v.typeOfX() == g.int1Ty:
    g.b.buildZExt(v, g.int8Ty, g.nn("bool.i8", v))
  elif v.typeOfX().getTypeKind() == llvm.IntegerTypeKind:
    g.buildTruncOrExt(v, g.int8Ty, true)
  else:
    v

proc isUnsigned(g: LLGen, typ: PType): bool =
  let typ = typ.skipTypes(abstractVarRange)

  typ.kind in {tyUInt .. tyUInt64, tyBool, tyChar, tySet} or
    (typ.kind == tyEnum and g.config.firstOrd(typ) >= 0)

proc buildTruncOrExt(
    g: LLGen, v: llvm.ValueRef, nt: llvm.TypeRef, unsigned: bool
): llvm.ValueRef =
  let
    vt = v.typeOfX()
    vtk = vt.getTypeKind()
    ntk = nt.getTypeKind()

  if vtk != llvm.IntegerTypeKind or ntk != llvm.IntegerTypeKind:
    return v

  let
    vw = vt.getIntTypeWidth()
    nw = nt.getIntTypeWidth()
  if vw == nw:
    v
  elif vw > nw:
    g.b.buildTrunc(v, nt, g.nn("toe.t", v))
  else: # vw < nw
    if unsigned:
      g.b.buildZExt(v, nt, g.nn("toe.z", v))
    else:
      g.b.buildSExt(v, nt, g.nn("toe.s", v))

proc buildNimIntCast(g: LLGen, v: llvm.ValueRef, unsigned: bool): llvm.ValueRef =
  g.buildTruncOrExt(v, g.intTy, unsigned)

proc buildTruncOrExt(
    g: LLGen, v: llvm.ValueRef, nt: llvm.TypeRef, typ: PType
): llvm.ValueRef =
  g.buildTruncOrExt(v, nt, g.isUnsigned(typ))

proc needsTerminator(b: llvm.BasicBlockRef): bool =
  b.getBasicBlockTerminator() == nil

proc needsTerminator(b: llvm.BuilderRef): bool =
  b.getInsertBlock().needsTerminator()

proc buildBrFallthrough(b: llvm.BuilderRef, next: llvm.BasicBlockRef) =
  # Add a br to the next block if the current block is not already terminated
  if b.needsTerminator():
    discard b.buildBr(next)

proc buildSetMask(
    g: LLGen, ty: llvm.TypeRef, ix: llvm.ValueRef, size: BiggestInt
): llvm.ValueRef =
  let
    mask =
      case size
      of 1: 7
      of 2: 15
      of 4: 31
      of 8: 63
      else: 7
    ty = if size <= 8: ty else: g.int8Ty
  # A bool element index is i1 - widen before masking (mask constants
  # do not fit in one bit)
  var ix = ix
  if ix.typeOfX() == g.int1Ty:
    ix = g.b.buildZExt(ix, g.int8Ty, g.nn("set.mask.zext", ix))
  var shift = g.b.buildAnd(
    ix, constInt(ix.typeOfX(), mask.culonglong, llvm.False), g.nn("set.mask", ix)
  )
  if ty != shift.typeOfX():
    shift = g.buildTruncOrExt(shift, ty, true)

  g.b.buildShl(ty.constInt(1, llvm.False), shift, g.nn("set.pos", ix))

proc buildSetGEP(g: LLGen, ty: llvm.TypeRef, vx, ix: llvm.ValueRef): llvm.ValueRef =
  let idx =
    g.b.buildLShr(ix, ix.typeOfX().constInt(3, llvm.False), g.nn("set.byte", ix))
  g.b.buildInboundsGEP2(ty, vx, [g.gep0, idx], g.nn("set.gep", vx))

proc buildSetGEPMask(
    g: LLGen, ty: llvm.TypeRef, vx, ix: llvm.ValueRef
): tuple[gep, mask: llvm.ValueRef] =
  (gep: g.buildSetGEP(ty, vx, ix), mask: g.buildSetMask(g.int8Ty, ix, 1))

proc buildLoad2(
    g: LLGen, ty: llvm.TypeRef, v: llvm.ValueRef, name = ""
): llvm.ValueRef =
  # Storage-form load: `ty` is the type of the memory being read (for a
  # bool, i8). Prefer the PType overload, which derives `ty` from the
  # type and keeps this decision in one place; use this overload only
  # when the LLVM type is already known not to be bool storage
  # (int/ptr/aggregate, `getAllocatedType()`, set element types, ...).
  g.b.buildLoad2(ty, v, g.nn("load", v) & name)

proc buildLoad2(g: LLGen, typ: PType, v: llvm.ValueRef, name = ""): llvm.ValueRef =
  # Lazy load: read a location in its storage form (bool: i8) and do
  # *not* narrow to i1 here. Narrowing happens only at value-use
  # boundaries (branch, call, return, arithmetic), via toBoolVal /
  # buildI1 / preCast, so a load-then-store of a bool emits no
  # extension/truncation round-trip.
  g.buildLoad2(g.llStorageType(typ), v, name)

proc buildStore(g: LLGen, v: llvm.ValueRef, dst: llvm.ValueRef): llvm.ValueRef =
  # Storage-form store: `v` must already be in the destination's
  # storage form (an i8 bool is stored as-is). Prefer the PType
  # overload, which performs the value->storage conversion; use this
  # overload only when `v` is already in storage form (int/ptr/
  # aggregate, values loaded with buildLoad2).
  g.b.buildStore(v, dst)

proc buildStore(
    g: LLGen, typ: PType, v: llvm.ValueRef, dst: llvm.ValueRef
): llvm.ValueRef =
  # Store a value in a location of PType `typ`, converting value form
  # to storage form only when they differ (bool: i1 -> i8; other
  # integer widths via preCast). Values already in storage form
  # (including i8 bools loaded with buildLoad2) pass through
  # unchanged, so load-then-store stays conversion-free.
  if typ == nil:
    g.buildStore(v, dst)
  else:
    g.buildStore(g.preCast(g.isUnsigned(typ), v, typ, g.llStorageType(typ)), dst)

proc buildLoadValue(
    g: LLGen, ty: llvm.TypeRef, v: llvm.ValueRef, name = ""
): llvm.ValueRef =
  if ty.getTypeKind() == llvm.ArrayTypeKind:
    g.b.buildInboundsGEP2(ty, v, [g.gep0, g.gep0], g.nn("loaa", v) & name)
  else:
    g.buildLoad2(ty, v, name)

proc buildLoadValue(g: LLGen, ty: llvm.TypeRef, v: LLValue, name = ""): LLValue =
  # The source remains the same, even though we're turning addess into value
  LLValue(v: g.buildLoadValue(ty, v.v, name), lode: v.lode, storage: v.storage)

proc buildLoadValue(g: LLGen, typ: PType, v: llvm.ValueRef, name = ""): llvm.ValueRef =
  # PType overload: load in storage form (bool: i8), lazy as buildLoad2.
  g.buildLoadValue(g.llStorageType(typ), v, name)

proc buildLoadValue(g: LLGen, typ: PType, v: LLValue, name = ""): LLValue =
  LLValue(v: g.buildLoadValue(typ, v.v, name), lode: v.lode, storage: v.storage)

proc maybeLoadValue[T: LLValue | llvm.ValueRef](
    g: LLGen, ty: llvm.TypeRef, v: T, load: bool, name = ""
): T =
  if load:
    g.buildLoadValue(ty, v, name)
  else:
    v

proc maybeLoadValue[T: LLValue | llvm.ValueRef](
    g: LLGen, typ: PType, v: T, load: bool, name = ""
): T =
  # PType overload: load in storage form (bool: i8) when `load`.
  g.maybeLoadValue(g.llStorageType(typ), v, load, name)

proc buildNot(g: LLGen, v: llvm.ValueRef): llvm.ValueRef =
  # `not` is a value operation: always produce i1, whatever form the
  # operand arrived in (i1 value or i8 storage)
  g.b.buildICmp(llvm.IntEQ, v, v.typeOfX().constNull(), g.nn("not", v))

proc buildBitnot(g: LLGen, v: llvm.ValueRef): llvm.ValueRef =
  let rhs = constAllOnes(v.typeOfX())
  g.b.buildXor(v, rhs, g.nn("bitnot", v))

proc isLargeType(g: LLGen, t: llvm.TypeRef): bool =
  # Large types in loads and stores lead to inefficient codegen - "large" is a
  # bit underdefined in this context, but it seems reasonable to base it off
  # pointers in general
  # See also https://llvm.org/docs/Frontend/PerformanceTips.html#avoid-loads-and-stores-of-large-aggregate-type
  let dl = g.m.getModuleDataLayout()
  (t.getTypeKind() in {llvm.ArrayTypeKind, llvm.StructTypeKind}) and
    (dl.storeSizeOfType(t) > (dl.pointerSize() * 2))

proc buildStoreNull(g: LLGen, ty: llvm.TypeRef, tgt: llvm.ValueRef) =
  # llvm.constNull can take up a lot of space - use memset instead for large values
  if g.isLargeType(ty):
    g.callMemset(tgt, g.constInt8(0), g.constStoreSize(ty))
  else:
    discard g.buildStore(ty.constNull(), tgt)

proc attachFuncletBundle(g: LLGen, v: llvm.ValueRef): llvm.ValueRef =
  # WebAssembly funclet EH: every non-intrinsic call inside a funclet region
  # must carry a `"funclet"` operand bundle pointing at the region's pad, else
  # WinEHPrepare deletes it. No-op outside a region (funcletPad == nil) and for
  # intrinsics (the pipeline skips those anyway).
  # Adding a bundle to a call that lacks one clones the call and erases the
  # original, so the (possibly new) value must be returned to the caller.
  if g.f.funcletPad != nil:
    return nimSetFuncletBundle(v, g.f.funcletPad)
  v

# Wrappers around the builder's call/invoke that attach the funclet bundle when
# we're generating inside a funclet region. All call sites go through these.
proc buildCall2(
    g: LLGen,
    fty: llvm.TypeRef,
    f: llvm.ValueRef,
    args: openArray[llvm.ValueRef],
    name: cstring,
): llvm.ValueRef =
  # A void result cannot be named (LLVM asserts); drop the name in that case.
  let name =
    if fty.getReturnType().getTypeKind() == llvm.VoidTypeKind:
      cstring("")
    else:
      name
  g.attachFuncletBundle(g.b.buildCall2(fty, f, args, name))

proc buildInvoke2(
    g: LLGen,
    fty: llvm.TypeRef,
    f: llvm.ValueRef,
    args: openArray[llvm.ValueRef],
    then: llvm.BasicBlockRef,
    catch: llvm.BasicBlockRef,
    name: cstring = "",
): llvm.ValueRef =
  # A void result cannot be named (LLVM asserts); drop the name in that case.
  let name =
    if fty.getReturnType().getTypeKind() == llvm.VoidTypeKind:
      cstring("")
    else:
      name
  g.attachFuncletBundle(g.b.buildInvoke2(fty, f, args, then, catch, name))

proc invokeOrCall(
    g: LLGen,
    fty: llvm.TypeRef,
    f: llvm.ValueRef,
    args: openArray[llvm.ValueRef],
    then: llvm.BasicBlockRef,
    name: cstring,
    createThen: bool,
): llvm.ValueRef =
  # Call `f`, as an `invoke` unwinding to the innermost try's pad when one is
  # active, otherwise as a plain `call`. With `createThen`, a fresh successor
  # block is created and entered after the invoke; otherwise the caller-owned
  # `then` is branched to after a plain call (and is the invoke's successor).
  # The void-name rule lives in buildCall2/buildInvoke2.
  if g.f.nestedTryStmts.len > 0:
    let pad = g.f.nestedTryStmts[^1].pad
    if pad != nil:
      let then =
        if createThen:
          g.b.appendBasicBlockInContext(g.lc, g.nn("invoke.then", f))
        else:
          then
      result = g.buildInvoke2(fty, f, args, then, pad, name)
      if createThen:
        g.b.positionAndMoveToEnd(then)
      return
  result = g.buildCall2(fty, f, args, name)
  if not createThen:
    discard g.b.buildBr(then)

proc buildCallOrInvoke(
    g: LLGen,
    fty: llvm.TypeRef,
    f: llvm.ValueRef,
    args: openArray[llvm.ValueRef],
    name: cstring,
): llvm.ValueRef =
  g.invokeOrCall(fty, f, args, nil, name, createThen = true)

proc buildCallOrInvokeBr(
    g: LLGen,
    fty: llvm.TypeRef,
    f: llvm.ValueRef,
    then: llvm.BasicBlockRef,
    args: openArray[llvm.ValueRef],
    name: cstring,
): llvm.ValueRef =
  g.invokeOrCall(fty, f, args, then, name, createThen = false)

proc buildOpenArray(g: LLGen, data, len: llvm.ValueRef): llvm.ValueRef =
  let a0 =
    g.b.buildInsertValue(g.llOpenArrayType.constNull(), data, 0, g.nn("a0", data))
  g.b.buildInsertValue(a0, len, 1, g.nn("a1", data))

proc loadNimSeqLen(g: LLGen, v: llvm.ValueRef): llvm.ValueRef =
  if optSeqDestructors in g.config.globalOptions:
    g.b.buildExtractValue(v, 0, g.nn("len", v))
  else:
    g.withNotNilOrNull(v, g.intTy):
      let gep = g.buildNimSeqLenGEP(v)
      g.buildLoad2(g.intTy, gep)

proc getNimSeqDataPtr(
    g: LLGen, seqTy: llvm.TypeRef, v: llvm.ValueRef, idx: llvm.ValueRef = g.gep0
): llvm.ValueRef =
  if optSeqDestructors in g.config.globalOptions:
    let payload = g.b.buildExtractValue(v, 1, g.nn("payload", v))
    g.withNotNilOrNull(payload, g.ptrTy):
      g.b.buildInboundsGEP2(seqTy, payload, [g.gep0, g.gep1, idx], g.nn("data", v))
  else:
    g.withNotNilOrNull(v, g.ptrTy):
      g.buildNimSeqDataGEP(seqTy, v, idx)

proc isObjLackingTypeField(typ: PType): bool =
  (typ.kind == tyObject) and
    ((tfFinal in typ.flags) and (typ.baseClass == nil) or isPureObject(typ))

proc isNimStringV2Type(g: LLGen, t: PType): bool =
  ## The object representation of `string` (the type behind the magic
  ## NewString/NewStringOfCap procs). Compare by `PSym` identity, not by
  ## name: a name check would also match an unrelated user type that
  ## happens to be called `NimStringV2`, flipping the sret convention
  ## on one side of a call only.
  if t.sym == nil:
    return false
  if g.nimStringV2Sym == nil:
    g.nimStringV2Sym = g.graph.getCompilerProc("NimStringV2")
  g.nimStringV2Sym != nil and t.sym == g.nimStringV2Sym

proc isInvalidReturnType(g: LLGen, rettype: PType): bool =
  # Large return types lead to inefficient codegen, so we avoid them here - the
  # cgen also points out that types with refs in them need special treatment -
  # it's not certain this is the case, but let's follow the practise..

  if rettype == nil:
    false
  else:
    let t = skipTypes(rettype, typedescInst)
    if t.kind in {tyObject, tyTuple, tyArray} or
        t.kind == tyProc and t.callConv == ccClosure:
      # GC and type fields are only problems when returning directly, apparently
      # In particular, the distinction is needed because the mNewString* magics
      # use different return value types through an importc trick in the
      # declaration of newStringOfCap vs rawNewString etc
      # cgen doesn't support returning any arrays by value - we'll avoid it
      # for arrays  of ref etc but value arrays will hopefully be fine
      # TODO this looks wrong, but let's follow the cgen for now
      # NimStringV2 is the object representation of `string`, but the magic
      # "NewString"/"NewStringOfCap", makes call sites see the builtin `string`
      # (tyString, handled below) while the callee definitions are declared with
      # NimStringV2 (tyObject). Both sides must agree on the sret convention, so
      # the object form of the string representation is an invalid return type
      # as well.
      g.isLargeType(g.llType(t)) or containsGarbageCollectedRef(t) or
        (t.kind == tyObject and not isObjLackingTypeField(t)) or
        (t.kind == tyObject and g.isNimStringV2Type(t))
    else:
      # With the destructor-based MM, `string`/`seq` not "large" by
      # isLargeType's >2-pointer rule, so they would be returned by value.
      # But a raising proc can leave a partially built string/seq in its result
      # slot: with the hidden pointer (sret) convention the value is built
      # directly in caller-owned storage, where the frontend's injected
      # destructor calls already register its destruction on the exception path
      # - so unwinding frees it. Returned by value, the partial value dies in
      # the callee's frame.
      (
        (
          t.kind in {tyString, tySequence} and
          optSeqDestructors in g.config.globalOptions
        ) or g.isLargeType(g.llType(t))
      ) and (tfByCopy notin rettype.flags)

proc llSizeBytes(g: LLGen, t: llvm.TypeRef): int64 =
  int64(sizeOfXTypeInBits(g.m.getModuleDataLayout(), t)) div 8

proc usesCStructReturn(g: LLGen, s: PSym, ftyp: PType): bool =
  ## C functions (importc) returning small structs use the C ABI, not Nim's
  ## internal sret convention: on x86-64, structs of 16 bytes or less are
  ## returned directly in registers (e.g. `div_t`). Other targets (wasm32,
  ## BPF) return these structs indirectly.
  s != nil and g.config.target.targetCPU == cpuAmd64 and sfImportc in s.flags and
    ftyp[0] != nil and ftyp[0].kind in {tyTuple, tyObject} and
    g.llSizeBytes(g.llType(ftyp[0])) <= 16

proc isPackedIntRet(g: LLGen, t: PType): bool =
  ## Per the SysV x86-64 ABI, an 8-byte struct of only integer data is
  ## returned in a single RAX register (as i64), not as separate 32-bit
  ## fields - this matches how glibc implements e.g. `div` (which packs
  ## `div_t` into RAX) and how clang declares such functions (as returning
  ## i64). 16-byte structs are returned in RAX/RDX as the struct type.
  if t == nil or t.kind notin {tyObject, tyTuple}:
    return false
  let st = g.llType(t)
  if st.getTypeKind() != llvm.StructTypeKind or g.llSizeBytes(st) != 8:
    return false
  for e in st.getStructElementTypes():
    if e.getTypeKind() != llvm.IntegerTypeKind:
      return false
  true

proc cRetLLType(g: LLGen, t: PType): llvm.TypeRef =
  ## The LLVM type for a C function's small-struct return on x86-64: i64 for
  ## an 8-byte all-integer struct (single RAX), else the struct type.
  if g.isPackedIntRet(t):
    g.int64Ty
  else:
    g.llType(t)

proc debugSize(g: LLGen, ty: llvm.TypeRef): uint32 =
  let dl = g.m.getModuleDataLayout()
  sizeOfXTypeInBits(dl, ty).uint32

proc debugSize(g: LLGen, typ: PType): uint32 =
  # Storage size: a bool occupies a byte in memory, even though its
  # value type is i1 (see llStorageType)
  g.debugSize(g.llStorageType(typ))

proc debugOffset(g: LLGen, ty: llvm.TypeRef, element: int): uint32 =
  let dl = g.m.getModuleDataLayout()
  dl.offsetOfElement(ty, cuint element).uint32 * 8

proc debugGetLine(g: LLGen, sym: PSym): (llvm.MetadataRef, cuint) =
  let
    idx = if sym == nil: g.config.projectMainIdx else: sym.info.fileIndex
    line =
      if sym == nil:
        cuint 1
      else:
        cuint sym.info.line

  if int(idx) in g.dfiles:
    return (g.dfiles[int(idx)], line)

  let
    path = g.config.toFullPath(idx)
    (dir, fn) = path.splitPath()
    df = g.d.dIBuilderCreateFile(fn, dir)

  g.dfiles[int(idx)] = df
  (df, line)

proc debugGetFile(g: LLGen, idx: FileIndex): llvm.MetadataRef =
  if int(idx) in g.dfiles:
    return g.dfiles[int(idx)]

  let path = g.config.toFullPath(idx)
  let (dir, fn) = path.splitPath()
  result = g.d.dIBuilderCreateFile(fn, dir)

  g.dfiles[int(idx)] = result

proc debugStructType(g: LLGen, typ: PType): llvm.MetadataRef
proc debugMagicType(g: LLGen, name: string): llvm.MetadataRef
proc debugProcType(g: LLGen, typ: PType, closure: bool): seq[llvm.MetadataRef]

proc debugEnumType(g: LLGen, typ: PType): llvm.MetadataRef =
  let sig = hashType(typ, g.config)
  if sig in g.dstructs:
    return g.dstructs[sig]
  let
    name = g.llName(typ, sig)
    (df, line) = g.debugGetLine(typ.sym)
    unsigned = g.config.firstOrd(typ) >= 0
  var enumerators: seq[MetadataRef]
  for i in 0 ..< typ.n.len:
    let n = typ.n[i].sym
    enumerators.add(
      g.d.dIBuilderCreateEnumerator(
        if n.ast == nil: n.name.s else: n.ast.strVal, n.position.int64, unsigned
      )
    )
  result = g.d.dIBuilderCreateEnumerationType(
    df, name, df, line, g.debugSize(typ), 0, enumerators, nil
  )
  g.dstructs[sig] = result

proc debugType(g: LLGen, typ: PType): llvm.MetadataRef =
  if g.d == nil:
    return nil
  case typ.kind
  of tyBool:
    g.dtypes[tyBool]
  of tyChar:
    g.dtypes[tyChar]
  of tyNil:
    g.dtypes[tyPointer]
  of tyTyped, tyNone:
    g.dtypes[tyChar]
  # void*?
  of tyGenericBody, tyGenericInst, tyGenericInvocation, tyGenericParam, tyDistinct,
      tyOrdinal, tyTypeDesc, tyAlias, tySink, tyUserTypeClass, tyUserTypeClassInst,
      tyInferred, tyStatic, tyOwned:
    g.debugType(typ.last)
  of tyEnum:
    g.debugEnumType(typ)
  of tyArray:
    let et = g.debugType(typ.elemType)
    g.d.dIBuilderCreateArrayType(
      g.debugSize(typ),
      0,
      et,
      [
        g.d.dIBuilderGetOrCreateSubrange(
          g.config.firstOrd(typ).toInt.int64, g.config.lengthOrd(typ).toInt.int64
        )
      ],
    )
  of tyUncheckedArray:
    let et = g.debugType(typ.elemType)
    g.d.dIBuilderCreateArrayType(0, 0, et, [g.d.dIBuilderGetOrCreateSubrange(0, -1)])
  of tyObject, tyTuple:
    g.debugStructType(typ)
  of tySet:
    let bits = g.debugSize(typ)
    if bits <= 8 * 8:
      g.d.dIBuilderCreateBasicType("set" & $bits, bits, DW_ATE_unsigned)
    else:
      g.d.dIBuilderCreateArrayType(
        bits,
        0,
        g.dtypes[tyUInt8],
        [g.d.dIBuilderGetOrCreateSubrange(0, bits.int64 div 8)],
      )
  of tyRange:
    g.debugType(typ[0])
  of tyPtr, tyRef, tyVar, tyLent:
    g.d.dIBuilderCreatePointerType(g.debugType(typ.last), g.ptrBits, g.ptrBits, "")
  of tySequence:
    let sig = hashType(typ, g.config)
    if sig in g.dstructs:
      g.dstructs[sig]
    else:
      let
        name = g.llName(typ, sig)
        (df, line) = g.debugGetLine(typ.sym)
        payloadTy = g.llSeqPayloadType(typ)
        payloadBits = g.debugSize(payloadTy)
        payload = g.d.dIBuilderCreateStructType(
          df, name, df, line, payloadBits, 0, 0, nil, [], 0, nil, name
        )
        payloadPtr = g.d.dIBuilderCreatePointerType(payload, g.ptrBits, g.ptrBits, "")

        st =
          if optSeqDestructors in g.config.globalOptions:
            let
              seqTy = g.llType(typ)
              seqBits = g.debugSize(seqTy)

              st = g.d.dIBuilderCreateStructType(
                df, name & "V", df, line, seqBits, 0, 0, nil, [], 0, nil, name & "V"
              )
              elems = [
                g.d.dIBuilderCreateMemberType(
                  st, "len", df, line, g.ptrBits, 0, 0, 0, g.dtypes[tyInt]
                ),
                g.d.dIBuilderCreateMemberType(
                  st, "p", df, line, g.ptrBits, 0, g.ptrBits, 0, payloadPtr
                ),
              ]
            g.d.nimDICompositeTypeSetTypeArray(st, g.d.dIBuilderGetOrCreateArray(elems))
            st
          else:
            payloadPtr

      g.dstructs[sig] = st

      var elems =
        if optSeqDestructors in g.config.globalOptions:
          @[
            g.d.dIBuilderCreateMemberType(
              st, "cap", df, line, g.ptrBits, 0, 0, 0, g.dtypes[tyInt]
            )
          ]
        else:
          let sup = g.debugMagicType("TGenericSeq")
          @[
            g.d.dIBuilderCreateMemberType(
              st, "Sup", df, line, payloadBits, 0, 0, 0, sup
            )
          ]
      if typ.elemType.kind != tyEmpty:
        let
          dt = g.debugType(typ.elemType)
          data = g.d.dIBuilderCreateMemberType(
            payload,
            "data",
            df,
            0,
            0,
            0,
            g.debugOffset(payloadTy, 1),
            0,
            g.d.dIBuilderCreateArrayType(
              0, 0, dt, [g.d.dIBuilderGetOrCreateSubrange(0, -1)]
            ),
          )
        elems.add(data)
      g.d.nimDICompositeTypeSetTypeArray(payload, g.d.dIBuilderGetOrCreateArray(elems))

      st
  of tyProc:
    if typ.callConv == ccClosure:
      let df = g.debugGetFile(g.config.projectMainIdx)
      g.d.dIBuilderCreateStructType(
        df,
        ".closure",
        df,
        0,
        g.ptrBits * 2,
        g.ptrBits,
        0,
        nil,
        [g.dtypes[tyPointer], g.dtypes[tyPointer]],
        0,
        nil,
        ".closure",
      )
    else:
      # A non-closure proc value is a pointer to a subroutine type
      let df = g.debugGetFile(g.config.projectMainIdx)
      g.d.dIBuilderCreatePointerType(
        g.d.dIBuilderCreateSubroutineType(df, g.debugProcType(typ, false)),
        g.ptrBits,
        g.ptrBits,
        "",
      )
  of tyPointer:
    g.dtypes[tyPointer]
  of tyOpenArray, tyVarargs:
    let
      sig = hashType(typ, g.config)
      st =
        if sig in g.dstructs:
          g.dstructs[sig]
        else:
          let
            (df, line) = g.debugGetLine(typ.sym)
            name = g.llName(typ, sig)
            st = g.d.dIBuilderCreateStructType(
              df, name, df, 0, g.ptrBits * 2, g.ptrBits, 0, nil, [], 0, nil, name
            )

          g.dstructs[sig] = st

          let
            p = g.d.dIBuilderCreatePointerType(
              g.debugType(typ.elemType), g.ptrBits, g.ptrBits, ""
            )

            elems = [
              g.d.dIBuilderCreateMemberType(
                st, "data", df, line, g.ptrBits, g.ptrBits, 0, 0, p
              ),
              g.d.dIBuilderCreateMemberType(
                st, "len", df, line, g.ptrBits, g.ptrBits, g.ptrBits, 0, g.dtypes[tyInt]
              ),
            ]

          g.d.nimDICompositeTypeSetTypeArray(st, g.d.dIBuilderGetOrCreateArray(elems))

          st
    st
  of tyString:
    if g.dtypes[tyString] == nil:
      g.dtypes[tyString] =
        if optSeqDestructors in g.config.globalOptions:
          g.debugMagicType("NimStringV2")
        else:
          g.d.dIBuilderCreatePointerType(
            g.debugMagicType("NimStringDesc"), g.ptrBits, g.ptrBits, ""
          )
    g.dtypes[tyString]
  of tyCString:
    g.dtypes[tyCString]
  of tyInt .. tyUInt64:
    g.dtypes[typ.kind]
  else:
    g.config.internalError("Unhandled debug type " & $typ.kind)
    nil

proc debugFieldName(field: PSym, typ: PType): string =
  if (typ.sym != nil) and ({sfImportc, sfExportc} * typ.sym.flags != {}):
    $field.loc.snippet
  else:
    mangle(field.name.s)

proc aligned(address, alignment: int): int =
  (address + (alignment - 1)) and not (alignment - 1)

proc maxAlign(g: LLGen, n: PNode): int =
  ## Largest best alignment for a type node
  case n.kind
  of nkRecList:
    foldl((0 ..< n.len), max(a, g.maxAlign(n[b])), 1)
  of nkRecCase:
    let
      tags = n[0].sym
      tagAlign = g.getBestAlign(tags.typ, g.llType(tags.typ))

    foldl((1 ..< n.len), max(a, g.maxAlign(n[b].lastSon)), tagAlign)
  of nkSym:
    let field = n.sym
    if field.typ.isEmptyType():
      1
    else:
      g.getBestAlign(field.typ, g.llType(field.typ))
  else:
    g.config.internalError(n.info, "maxAlign")
    0

proc addField(
    g: LLGen,
    mapper: var FieldMapper,
    ty: llvm.TypeRef,
    size, align: int,
    pad: proc(bytes: int) = nil,
): int =
  let
    dl = g.m.getModuleDataLayout()
    abi = aligned(mapper.offset, int(dl.aBIAlignmentOfType(ty)))
    align = if mapper.packed: 1 else: align
    aligned = aligned(mapper.offset, align)

  assert align == 1 or not mapper.packed

  mapper.maxSize = max(mapper.maxSize, size)
  mapper.maxAlign = max(mapper.maxAlign, align)
  if aligned > abi:
    # LLVM takes care of ABI alignment, no need to emit a pad
    # TODO let's hope it doesn't use preferred alignment
    if pad != nil:
      pad(aligned - mapper.offset)
    mapper.element += 1

  mapper.offset = aligned + size

  let elem = mapper.element
  mapper.element += 1
  elem

proc addField(
    g: LLGen,
    mapper: var FieldMapper,
    ty: llvm.TypeRef,
    typ: PType,
    pad: proc(bytes: int) = nil,
): int =
  let
    size = g.getBestSize(typ, ty)
    align =
      if mapper.packed:
        1
      else:
        g.getBestAlign(typ, ty)

  g.addField(mapper, ty, size, align, pad)

proc addField(
    g: LLGen,
    mapper: var FieldMapper,
    ty: llvm.TypeRef,
    sym: PSym,
    pad: proc(bytes: int) = nil,
): int =
  let
    size = g.getBestSize(sym.typ, ty)
    align =
      if mapper.packed:
        1
      else:
        max(g.getBestAlign(sym.typ, ty), sym.alignment)

  g.addField(mapper, ty, size, align, pad)

func caseTypeName(t: llvm.TypeRef, tag: PSym, index: int): string =
  $t.getStructName() & "_" & tag.name.s & "_" & $index

proc debugStructFields(
    g: LLGen,
    mapper: var FieldMapper,
    n: PNode,
    dty: llvm.MetadataRef,
    members: var seq[MetadataRef],
    typ: PType,
    ty: llvm.TypeRef,
) =
  case n.kind
  of nkRecList:
    for child in n:
      g.debugStructFields(mapper, child, dty, members, typ, ty)
  of nkRecCase:
    let tags = n[0].sym

    block:
      let
        element = g.addField(mapper, g.llStorageType(tags.typ), tags)
        name = debugFieldName(tags, typ)

        (df, line) = g.debugGetLine(tags)
        member = g.d.dIBuilderCreateMemberType(
          dty,
          name,
          df,
          line.cuint,
          g.debugSize(tags.typ),
          0,
          g.debugOffset(ty, element),
          0,
          g.debugType(tags.typ),
        )

      members.add(member)

    block:
      let
        storeName = caseTypeName(ty, tags, 0)
        storeTy = g.lc.getTypeByName2(storeName)
        (df, line) = g.debugGetLine(tags)
        bits = g.debugSize(storeTy)
        storeType = g.d.dIBuilderCreateStructType(
          df, storeName, df, line, bits, 0, 0, nil, [], 0, nil, storeName
        )

        maxAlign = foldl(1 ..< n.len, max(a, g.maxAlign(n[b].lastSon)), 1)
        element = g.addField(
          mapper,
          storeTy,
          g.m.getModuleDataLayout().aBISizeOfType(storeTy).int,
          maxAlign,
        )

      var storeFields: seq[MetadataRef]

      # Describe each variant branch as its own struct, overlaid at
      # offset 0 in the union-style store type
      for bi in 1 ..< n.len:
        let
          branch = n[bi]
          branchName = caseTypeName(ty, tags, bi)
          branchTy = g.lc.getTypeByName2(branchName)
        if branchTy == nil:
          continue
        let branchType = g.d.dIBuilderCreateStructType(
          df,
          branchName,
          df,
          line,
          g.debugSize(branchTy),
          0,
          0,
          nil,
          [],
          0,
          nil,
          branchName,
        )
        var branchFields: seq[MetadataRef]
        var bmapper = FieldMapper(packed: tfPacked in typ.flags)
        g.debugStructFields(
          bmapper, branch.lastSon, branchType, branchFields, typ, branchTy
        )
        g.d.nimDICompositeTypeSetTypeArray(
          branchType, g.d.dIBuilderGetOrCreateArray(branchFields)
        )
        storeFields.add(
          g.d.dIBuilderCreateMemberType(
            storeType,
            branchName,
            df,
            line.cuint,
            g.debugSize(branchTy),
            0,
            0,
            0,
            branchType,
          )
        )

      g.d.nimDICompositeTypeSetTypeArray(
        storeType, g.d.dIBuilderGetOrCreateArray(storeFields)
      )

      let member = g.d.dIBuilderCreateMemberType(
        storeType,
        storeName,
        df,
        line.cuint,
        bits,
        0,
        g.debugOffset(ty, element),
        0,
        storeType,
      )

      members.add(member)
  of nkSym:
    let field = n.sym
    if field.typ.isEmptyType():
      return

    let
      element = g.addField(mapper, g.llStorageType(field.typ), field)
      name = debugFieldName(field, typ)
      (df, line) = g.debugGetLine(field)
      member = g.d.dIBuilderCreateMemberType(
        dty,
        name,
        df,
        line.cuint,
        g.debugSize(field.typ),
        0,
        g.debugOffset(ty, element),
        0,
        g.debugType(field.typ),
      )

    members.add(member)
  else:
    g.config.internalError(n.info, "debugStructFields")

proc debugStructType(g: LLGen, typ: PType): llvm.MetadataRef =
  if typ == nil:
    return

  let typ = typ.skipTypes(abstractPtrs)
  if typ.kind == tyString:
    return g.debugType(typ)

  let sig = hashType(typ, g.config)
  if sig in g.dstructs:
    return g.dstructs[sig]

  let
    name = g.llName(typ, sig)
    ty = g.llType(typ)
    (df, line) = g.debugGetLine(typ.sym)

  # Create struct/union before setting body in case it's recursive
  result =
    if tfUnion in typ.flags:
      g.d.dIBuilderCreateUnionType(
        df, name, df, line, g.debugSize(ty), 0, 0, [], 0, name
      )
    else:
      g.d.dIBuilderCreateStructType(
        df, name, df, line, g.debugSize(ty), 0, 0, nil, [], 0, nil, name
      )

  g.dstructs[sig] = result

  var members = newSeq[MetadataRef]()
  if tfUnion in typ.flags:
    # All union fields overlay at offset 0
    if typ.kind == tyObject:
      for child in typ.n:
        if child.kind == nkSym and not child.sym.typ.isEmptyType():
          let
            field = child.sym
            (df2, line2) = g.debugGetLine(field)
          members.add(
            g.d.dIBuilderCreateMemberType(
              result,
              debugFieldName(field, typ),
              df2,
              line2,
              g.debugSize(field.typ),
              0,
              0,
              0,
              g.debugType(field.typ),
            )
          )
    else:
      for tf in typ.kids:
        if tf.isEmptyType():
          continue
        let
          mline =
            if tf.sym != nil:
              cuint tf.sym.info.line
            else:
              line
          mname = "tup" & $members.len()
        members.add(
          g.d.dIBuilderCreateMemberType(
            result, mname, df, mline, g.debugSize(tf), 0, 0, 0, g.debugType(tf)
          )
        )
  else:
    var mapper = FieldMapper(packed: tfPacked in typ.flags)

    if typ.kind == tyObject:
      if typ[0] != nil:
        let supTyp = typ[0].skipTypes(skipPtrs)
        discard g.addField(mapper, g.llStorageType(supTyp), supTyp)

        let member = g.d.dIBuilderCreateMemberType(
          result, "Sup", df, line, g.debugSize(supTyp), 0, 0, 0, g.debugType(supTyp)
        )

        members.add(member)
      elif typ.hasMTypeField():
        discard g.addField(mapper, g.ptrTy, int(g.ptrBits div 8), int(g.ptrBits div 8))
        let
          tnt = g.debugMagicType("TNimType")
          tntp = g.d.dIBuilderCreatePointerType(tnt, g.ptrBits, g.ptrBits, "")
          member = g.d.dIBuilderCreateMemberType(
            result, "m_type", df, line, g.ptrBits, g.ptrBits, 0, 0, tntp
          )

        members.add(member)

      g.debugStructFields(mapper, typ.n, result, members, typ, ty)
    else:
      for tf in typ.kids:
        if tf.isEmptyType():
          continue
        let
          mline =
            if tf.sym != nil:
              cuint tf.sym.info.line
            else:
              line
          element = g.addField(mapper, g.llStorageType(tf), tf)
          mname = "tup" & $members.len()
          msize = g.debugSize(tf)
          moffset = g.debugOffset(ty, element)
          mdty = g.debugType(tf)
          member = g.d.dIBuilderCreateMemberType(
            result, mname, df, mline, msize, 0, moffset, 0, mdty
          )
        members.add(member)

  g.d.nimDICompositeTypeSetTypeArray(result, g.d.dIBuilderGetOrCreateArray(members))

proc debugMagicType(g: LLGen, name: string): llvm.MetadataRef =
  g.debugType(g.graph.getCompilerProc(name).typ)

proc debugProcParamType(g: LLGen, sym: PSym, retType: PType): llvm.MetadataRef =
  let dt = g.debugType(sym.typ)
  if g.llPassAsPtr(sym, retType):
    g.d.dIBuilderCreatePointerType(dt, g.ptrBits, g.ptrBits, "")
  else:
    dt

proc debugProcType(g: LLGen, typ: PType, closure: bool): seq[llvm.MetadataRef] =
  let retType =
    if typ[0] == nil:
      nil
    else:
      g.debugType(typ[0])
  if retType != nil and g.isInvalidReturnType(typ[0]):
    result.add(nil)
    result.add(g.d.dIBuilderCreatePointerType(retType, g.ptrBits, g.ptrBits, ""))
  else:
    result.add(retType)

  for param in typ.procParams():
    let at = g.debugProcParamType(param.sym, typ[0])
    result.add(at)

  if closure:
    result.add(g.dtypes[tyPointer])

proc debugGetScope(g: LLGen): llvm.MetadataRef =
  if g.f != nil: g.f.ds else: g.dcu

proc debugLocation(g: LLGen, info: TLineInfo): MetadataRef =
  # This scope ensures that even for top-level statements, the right file is
  # used together with the line and column - it happens this way because we
  # dump such statements from all nim modules into a single `main` function.
  # It's a bit of a hack, better would be to control this more tightly so as to
  # avoid creating all these scopes - we should also be creating
  # a new lexical scope whenever a new block begins - probably somewhere around
  # startBlock..
  let scope = g.d.dIBuilderCreateLexicalBlockFile(
    g.debugGetScope(), g.debugGetFile(info.fileIndex), 0
  )

  g.lc.dIBuilderCreateDebugLocation(
    max(info.line, 1).cuint, max(info.col, 1).cuint, scope, nil
  )

proc debugUpdateLoc(g: LLGen, n: PNode) =
  if g.d == nil:
    return
  if n == nil:
    g.b.setCurrentDebugLocation2(
      g.lc.dIBuilderCreateDebugLocation(1, 1, g.debugGetScope(), nil)
    )
  else:
    let dlm = g.debugLocation(n.info)
    g.b.setCurrentDebugLocation2(dlm)

proc debugUpdateLoc(g: LLGen, sym: PSym) =
  if g.d == nil:
    return
  if sym == nil:
    g.b.setCurrentDebugLocation2(
      g.lc.dIBuilderCreateDebugLocation(1, 1, g.debugGetScope(), nil)
    )
  else:
    let dlm = g.debugLocation(sym.info)
    g.b.setCurrentDebugLocation2(dlm)

proc debugVariable(g: LLGen, sym: PSym, v: llvm.ValueRef, argNo = -1) =
  if g.d == nil:
    return

  # DW_AT_name is the source name; the mangled form is only a linkage name
  let vname =
    if sym.name.s.len > 0:
      sym.name.s
    else:
      g.llName(sym)
  let
    dt = g.debugType(sym.typ)
    scope = g.debugGetScope()
    (df, line) = g.debugGetLine(sym)
    vd =
      if argNo == -1:
        g.d.dIBuilderCreateAutoVariable(scope, vname, df, line, dt, false, 0, 0)
      else:
        g.d.dIBuilderCreateParameterVariable(
          scope, vname, argNo.cuint, df, line, dt, false, 0
        )

  discard g.d.dIBuilderInsertDeclareRecordAtEnd(
    v,
    vd,
    g.d.dIBuilderCreateExpression(nil, 0),
    llvm.valueAsMetadata(g.b.getCurrentDebugLocation()),
    g.b.getInsertBlock(),
  )

proc debugGlobal(g: LLGen, sym: PSym, v: llvm.ValueRef) =
  if g.d == nil:
    return

  let
    dt = g.debugType(sym.typ)
    linkageName = g.llName(sym)
    name = if sym.name.s.len == 0: linkageName else: sym.name.s
    (df, line) = g.debugGetLine(sym)

  let gve = g.d.dIBuilderCreateGlobalVariableExpression(
    g.dcu,
    name,
    linkageName,
    df,
    line,
    dt,
    false,
    dIBuilderCreateExpression(g.d, nil, 0),
    nil,
    0,
  )
  v.nimSetMetadataGlobal(g.dbgKind, g.lc.metadataAsValue(gve))

proc debugFunction(
    g: LLGen, sym: PSym, params: openArray[llvm.MetadataRef], f: llvm.ValueRef
): llvm.MetadataRef =
  let
    (df, line) = g.debugGetLine(sym)
    st = g.d.dIBuilderCreateSubroutineType(df, params)
    linkageName = $f.getValueName()
    name = if sym == nil or sym.name.s.len == 0: linkageName else: sym.name.s
  result = g.d.dIBuilderCreateFunction(
    df, name, linkageName, df, line, st, false, true, line, 0, false
  )
  f.setSubprogram(result)

proc llMagicType(g: LLGen, name: string): llvm.TypeRef =
  g.llType(g.graph.getCompilerProc(name).typ)

proc llStringPayloadType(g: LLGen): llvm.TypeRef =
  if g.stringTy == nil:
    if optSeqDestructors in g.config.globalOptions:
      g.stringTy = g.llMagicType("NimStrPayload")
    else:
      g.stringTy = g.llMagicType("NimStringDesc")
  g.stringTy

proc llStringType(g: LLGen): llvm.TypeRef =
  if g.primitives[tyString] == nil:
    g.primitives[tyString] =
      if optSeqDestructors in g.config.globalOptions:
        # strings are value types (NimStringV2)
        g.llMagicType("NimStringV2")
      else:
        g.ptrTy # g.llStringPayloadType().pointerType()
  g.primitives[tyString]

proc llGenericSeqType(g: LLGen): llvm.TypeRef =
  if g.genericSeqTy == nil:
    g.genericSeqTy = g.llMagicType("TGenericSeq")
  g.genericSeqTy

proc llOpenArrayType(g: LLGen): llvm.TypeRef =
  if g.primitives[tyOpenArray] == nil:
    g.primitives[tyOpenArray] = llvm.structCreateNamed(g.lc, ".openArray")
    llvm.structSetBody(g.primitives[tyOpenArray], [g.ptrTy, g.intTy])
  g.primitives[tyOpenArray]

proc llClosureType(g: LLGen): llvm.TypeRef =
  if g.closureTy == nil:
    g.closureTy = llvm.structCreateNamed(g.lc, ".closure")
    llvm.structSetBody(g.closureTy, [g.ptrTy, g.ptrTy])

  g.closureTy

proc llSeqPayloadType(g: LLGen, typ: PType): llvm.TypeRef =
  let typ = typ.skipTypes(abstractInst + tyUserTypeClasses)
  if typ.kind == tyString:
    return g.llStringPayloadType()

  let sig = hashType(typ, g.config)

  g.types.withValue(sig, st):
    return st[]

  let
    name = g.llName(typ, sig)
    st = structCreateNamed(g.lc, name)
  g.types[sig] = st

  let dataTy = llvm.arrayType(g.llStorageType(typ.elemType), 0)
  if optSeqDestructors in g.config.globalOptions:
    if typ.elemType.kind == tyEmpty:
      st.structSetBody([g.intTy])
    else:
      st.structSetBody([g.intTy, dataTy])
  else:
    if typ.elemType.kind == tyEmpty:
      st.structSetBody([g.llGenericSeqType()])
    else:
      st.structSetBody([g.llGenericSeqType(), dataTy])
  st

proc llStorageType(g: LLGen, typ: PType): llvm.TypeRef =
  ## The type used for *storage* (allocas, struct/array fields, globals,
  ## atomics): a bool occupies a byte in memory, even though its value
  ## type is i1. Everything else is identical to `llType`. A `var`/`lent`
  ## type is still a pointer, so it keeps `llType`'s pointer type.
  if typ != nil and typ.kind in {tyVar, tyLent}:
    g.llType(typ)
  elif isBoolType(typ):
    g.int8Ty
  else:
    g.llType(typ)

proc llType(g: LLGen, typ: PType, deep = true): llvm.TypeRef =
  case typ.kind
  of tyBool:
    # Bool values are i1; storage is i8 (see llStorageType)
    g.int1Ty
  of tyChar, tyNil, tyTyped, tyNone:
    g.primitives[typ.kind]
  of tyUntyped:
    g.primitives[tyNil] # untyped params are compile-time only; dummy type
  of tyGenericBody, tyGenericInst, tyGenericInvocation, tyGenericParam, tyDistinct,
      tyOrdinal, tyTypeDesc, tyAlias, tySink, tyUserTypeClass, tyUserTypeClassInst,
      tyInferred, tyStatic, tyOwned, tyOr:
    g.llType(typ.last, deep)
  of tyEnum:
    llvm.intTypeInContext(g.lc, g.config.getSize(typ).cuint * 8)
  of tyArray:
    let et = g.llStorageType(typ.elemType)
    # Even for unchecked arrays, we use lengthord here - echo for
    # example generates unchecked arrays with correct length set, and
    # if we skip length, there will be a local stack array of length
    # 0 here!
    # TODO check Int128 usage
    let n = cuint(g.config.lengthOrd(typ).toUInt)
    llvm.arrayType(et, n)
  of tyUncheckedArray:
    let et = g.llStorageType(typ.elemType)
    let n = cuint(0)
    llvm.arrayType(et, n)
  of tyObject, tyTuple:
    g.llStructType(typ, deep)
  of tySet:
    let size = g.config.getSize(typ).cuint
    if size <= 8:
      llvm.intTypeInContext(g.lc, size * 8)
    else:
      llvm.arrayType(g.primitives[tyUInt8], size)
  of tyRange:
    g.llType(typ.skipModifier)
  of tyPtr, tyRef, tyVar, tyLent:
    g.ptrTy # g.llType(typ.elemType, deep = false).pointerType()
  of tySequence:
    if g.primitives[tySequence] == nil:
      g.primitives[tySequence] =
        # In v1, a sequence is a pointer to a "len-capacity-data" blob - in v2, the
        # length moves up a level and a sequence is a "len-ptr" tuple where the
        # pointer points to a "capacity-data" blob
        if optSeqDestructors in g.config.globalOptions:
          let st = g.lc.structCreateNamed(".seq")
          st.structSetBody([g.intTy, g.ptrTy])
          st
        else:
          g.ptrTy # g.llSeqPayloadType(typ).pointerType()
    g.primitives[tySequence]
  of tyProc:
    if typ.callConv == ccClosure:
      g.llClosureType()
    else:
      g.ptrTy
  of tyPointer:
    g.ptrTy
  of tyOpenArray, tyVarargs:
    g.llOpenArrayType()
  of tyString:
    g.llStringType()
  of tyCString, tyInt .. tyUInt64:
    g.primitives[typ.kind]
  else:
    g.config.internalError("Unhandled type " & $typ.kind)
    nil

template preserve(v: typed, body: untyped): untyped =
  let old = v
  body
  v = old

proc addNimFunction(g: LLGen, name: cstring, ty: llvm.TypeRef): llvm.ValueRef =
  let f = g.m.addFunction(name, ty)
  nimSetFunctionAttributes(f)
  f

proc refFunction(
    g: LLGen, v: llvm.ValueRef, name: cstring, ty: llvm.TypeRef
): llvm.ValueRef =
  # Reference a global potentially declared in a different module - `v` might
  # not be valid at this point
  if g.round > 0:
    let tmp = g.m.getNamedFunction(name)
    if tmp == nil:
      let r = g.addNimFunction(name, ty)
      # TODO copy attributes
      # r.setLinkage(v.getLinkage())
      r
    else:
      tmp
  else:
    v

proc refGlobal(
    g: LLGen, v: llvm.ValueRef, name: cstring, ty: llvm.TypeRef
): llvm.ValueRef =
  # Reference a global potentially declared in a different module - `v` might
  # not be valid at this point
  if g.round > 0:
    let tmp = g.m.getNamedGlobal(name)
    if tmp == nil:
      let r = g.m.addGlobal(ty, name)
      # TODO copy attributes
      # r.setLinkage(v.getLinkage())
      r
    else:
      tmp
  else:
    v

proc refFunction(g: LLGen, v: LLValue, name: cstring, ty: llvm.TypeRef): LLValue =
  LLValue(v: g.refFunction(v.v, name, ty), lode: v.lode, storage: v.storage)

proc refGlobal(g: LLGen, v: LLValue, name: cstring, ty: llvm.TypeRef): LLValue =
  LLValue(v: g.refGlobal(v.v, name, ty), lode: v.lode, storage: v.storage)

proc getInitFunc(g: LLGen): LLFunc =
  if g.init == nil:
    let name =
      if {sfSystemModule, sfMainModule} * g.module.sym.flags == {}:
        g.module.sym.owner.name.s.mangle & "_" & g.module.sym.name.s.mangle
      else:
        g.module.sym.name.s.mangle

    let initType = llvm.functionType(g.voidTy, [])
    g.init =
      g.newLLFunc(g.addNimFunction("." & name & ".init." & $g.round, initType), nil)
    if g.d != nil:
      g.init.ds = g.debugFunction(g.module.sym, [], g.init.f)

    g.init.f.setLinkage(g.defaultFunctionLinkage())

    g.init.sections[secLastBody] = g.section(g.init, secBody)
    discard g.init.startBlock(nil, g.section(g.init, secReturn))

  g.init

proc finalize(g: LLGen) =
  let ret = g.section(g.f, secReturn)

  var last, cur: llvm.BasicBlockRef

  for sk in SectionKind:
    if last == g.f.sections[sk]:
      continue # secLastBody!

    cur = g.f.sections[sk]
    if cur == nil:
      continue

    if last == nil:
      if cur != g.f.f.getEntryBasicBlock():
        cur.moveBasicBlockBefore(g.f.f.getEntryBasicBlock())
    else:
      if sk notin {secLastPreinit, secLastBody}:
        cur.moveBasicBlockAfter(last)
      g.withBlock(last):
        if g.d != nil:
          let dl = g.lc.dIBuilderCreateDebugLocation(1, 1, g.f.ds, nil)
          g.b.setCurrentDebugLocation2(dl)

        g.b.buildBrFallthrough(cur)
    last = cur

  ret.moveBasicBlockAfter(g.f.f.getLastBasicBlock())

  for dead in g.f.deadBlocks:
    if dead.needsTerminator():
      g.withBlock(dead):
        if g.d != nil:
          let dl = g.lc.dIBuilderCreateDebugLocation(1, 1, g.f.ds, nil)
          g.b.setCurrentDebugLocation2(dl)
        discard g.b.buildUnreachable()

proc maxABIAlignment(dl: TargetDataRef, t: llvm.TypeRef): (culonglong, llvm.TypeRef) =
  case t.getTypeKind()
  of StructTypeKind:
    # Instead of returning the struct (whose alignment is based on its members),
    # we'll base maximum alignment on the members instead, which helps creating
    # efficient union stores
    if t.countStructElementTypes() == 0: # empty structs are possible
      (culonglong dl.aBIAlignmentOfType(t), t)
    else:
      var (maxAlign, biggest) = dl.maxABIAlignment(t.structGetTypeAtIndex(0))
      for i in cuint(1) ..< t.countStructElementTypes():
        let
          member = t.structGetTypeAtIndex(i)
          (align, max) = dl.maxABIAlignment(member)
        if align > maxAlign or (
          align == maxAlign and
          # Use store size as tie breaker to get a nice "natural" large type
          dl.storeSizeOfType(max) > dl.storeSizeOfType(biggest)
        ):
          biggest = max
          maxAlign = align
      if biggest == nil:
        (culonglong dl.aBIAlignmentOfType(t), t)
      else:
        (maxAlign, biggest)
  of ArrayTypeKind:
    dl.maxABIAlignment(t.getElementType())
  else:
    (culonglong dl.aBIAlignmentOfType(t), t)

proc unionStore(g: LLGen, fields: openArray[llvm.TypeRef]): seq[llvm.TypeRef] =
  ## Return a struct body suitable for storing the union of the given fields
  ## in a struct.
  ## The storage is constructed such that:
  ## * it is at least as large as the largest field, including any ABI padding
  ##   it might need
  ## * the first member is the most primitive type with the largest alignment
  ##   requirements - this ensures that the struct gets the correct "outer"
  ##   alignment
  var
    mostAligned: TypeRef
    maxSize, maxAlign, maxAlignSize: culonglong

  let dl = g.m.getModuleDataLayout()
  for field in fields:
    # We'll need as many bytes as the largest member of the variant needs
    let bsize = dl.aBISizeOfType(field)
    if bsize > maxSize:
      maxSize = bsize

    let (align, t) = dl.maxABIAlignment(field)

    if align > maxAlign or align == maxAlign and bsize > maxAlignSize:
      maxAlign = align
      mostAligned = t
      maxAlignSize = bsize

  let
    mostAlignedSize = max(dl.aBISizeOfType(mostAligned), culonglong(1))
    members = maxSize div mostAlignedSize
    spill = maxSize - (members * mostAlignedSize)
    head =
      if members == 1:
        mostAligned
      # Using an array here ensures storage is aligned and amenable to bulk
      # memory operations - we could also an array of i8, but empirically this
      # seems to lead to poor codegen as the bytes get copied one-by-one in
      # some cases - this could be investigated better
      else:
        llvm.arrayType(mostAligned, cuint members)

  if spill > 0:
    @[head, llvm.arrayType(g.primitives[tyUInt8], cuint spill)]
  else:
    @[head]

proc addStructFields(
    g: LLGen,
    elements: var seq[TypeRef],
    mapper: var FieldMapper,
    n: PNode,
    ty: llvm.TypeRef,
) =
  p("addStructFields", n, g.depth)
  case n.kind
  of nkRecList:
    for child in n:
      g.addStructFields(elements, mapper, child, ty)
  of nkRecCase:
    # In case objects ("tagged variants" or "tagged unions"), we'll create a
    # struct for every variant, then use a primitive blob type to reserve enough
    # memory based on the largest variant and the most aligned type
    let
      tags = n[0].sym
      tagTy = g.llStorageType(tags.typ)

    fillLocOf(tags, locField, n, OnUnknown)
    let ep = addr elements
    discard g.addField(mapper, tagTy, tags) do(pad: int):
      ep[].add(llvm.arrayType(g.primitives[tyUInt8], cuint pad))
    elements.add(tagTy)

    var
      branches: seq[llvm.TypeRef]
      maxAlign = 1

    for i in 1 ..< n.len:
      assert n[i].kind in {nkOfBranch, nkElse}
      let branch = g.lc.structCreateNamed(caseTypeName(ty, tags, i))

      var
        recElements: seq[TypeRef]
        recMapper = FieldMapper(packed: mapper.packed)
      g.addStructFields(recElements, recMapper, n[i].lastSon, branch)

      let
        tailPad = aligned(recMapper.maxSize, recMapper.maxAlign) - recMapper.maxSize
        dl = g.m.getModuleDataLayout()
        maxABIAlignment = foldl(recElements, max(a, dl.maxABIAlignment(b)[0].int), 0)
      if tailPad > maxABIAlignment:
        elements.add(llvm.arrayType(g.primitives[tyUInt8], cuint tailPad))

      branch.structSetBody(recElements, false)
      branches.add(branch)

      maxAlign = max(maxAlign, recMapper.maxAlign)

    let
      storeName = caseTypeName(ty, tags, 0)
      storeTy = g.lc.structCreateNamed(storeName)
      storeFields = g.unionStore(branches)
      dl = g.m.getModuleDataLayout()
    storeTy.structSetBody(storeFields, false)

    discard g.addField(mapper, storeTy, dl.aBISizeOfType(storeTy).int, maxAlign) do(
      pad: int
    ):
      ep[].add(llvm.arrayType(g.primitives[tyUInt8], cuint pad))
    elements.add(storeTy)
  of nkSym:
    let field = n.sym
    if field.typ.isEmptyType():
      return

    fillLocOf(field, locField, n, OnUnknown)

    let fieldTy = g.llStorageType(field.typ)
    let ep = addr elements
    discard g.addField(mapper, fieldTy, field) do(pad: int):
      ep[].add(llvm.arrayType(g.primitives[tyUInt8], cuint pad))
    elements.add(fieldTy)
  else:
    g.config.internalError(n.info, "addStructFields")

proc headerType(g: LLGen, name: string): llvm.TypeRef =
  # Here are replacements for some of the types in the nim standard library that
  # rely on c header parsing to work. This is a crude workaround that needs to
  # be replaced, but works for now, on linux/x86_64

  case name
  of "TFrame":
    let res = structCreateNamed(g.lc, "TFrame")
    res.structSetBody(
      [
        g.ptrTy, # res.pointerType(),
        g.primitives[tyCString],
        g.primitives[tyInt],
        g.primitives[tyCString],
        g.primitives[tyInt16],
        g.primitives[tyInt16],
        g.primitives[tyInt],
      ],
      false,
    )

    res
  of "TGenericSeq":
    # typeinfo.nim importc workaround
    g.lc.getTypeByName2("TGenericSeq")
  else:
    nil

proc checkIncomplete(g: LLGen, typ: PType, ty: llvm.TypeRef) =
  if tfIncompleteStruct notin typ.flags:
    let
      nimSize = g.config.getSize(typ)
      dl = g.m.getModuleDataLayout()
      llvmSize = dl.aBISizeOfType(ty)
      tname =
        if typ.sym != nil:
          if typ.sym.owner != nil:
            typ.sym.owner.name.s & "." & typ.sym.name.s
          else:
            typ.sym.name.s
        else:
          $typ
      info =
        if typ.sym != nil:
          typ.sym.info
        else:
          TLineInfo()
    if nimSize != szUnknownSize:
      doAssert nimSize.culonglong == llvmSize,
        "Nim and LLVM disagree about type size for " & tname & ": " & $nimSize & " vs " &
          $llvmSize
    else:
      g.config.message(
        info,
        hintUser,
        "Using LLVM size on incomplete object - check ABI and mark with {.completeStruct.}: " &
          tname & " = " & $llvmSize,
      )

proc llStructType(g: LLGen, typ: PType, deep: bool): llvm.TypeRef =
  if typ == nil:
    return

  let typ = typ.skipTypes(abstractPtrs)
  assert typ.kind in {tyObject, tyTuple}

  let sig = hashType(typ, g.config)
  if sig in g.types:
    return g.types[sig]

  let name = g.llName(typ, sig)

  result = g.headerType(name)
  if result != nil:
    g.types[sig] = result
    return

  # check if we have an opaque already - because llStructType may be called
  # recursively, we need to keep track of which opaques are being filled with
  # members (as opposed to simply not having members)
  if sig in g.opaques:
    result = g.opaques[sig]
    if not deep:
      return
    g.opaques.del(sig)
  else:
    # Create struct before setting body in case it's recursive
    result = structCreateNamed(g.lc, name)

    if not deep:
      g.opaques[sig] = result
      return

  g.types[sig] = result

  p("llStructType " & $typ, typ, g.depth)

  var
    elements = newSeq[TypeRef]()
    packed = tfPacked in typ.flags
    mapper = FieldMapper(packed: packed)

  if typ.kind == tyObject:
    if typ[0] != nil:
      let
        supTyp = typ[0].skipTypes(skipPtrs)
        supTy = g.llStorageType(supTyp)
      discard g.addField(mapper, supTy, supTyp)
      elements.add(g.llStructType(supTyp, deep)) # Sup
    elif typ.hasMTypeField():
      discard g.addField(mapper, g.ptrTy, int(g.ptrBits div 8), int(g.ptrBits div 8))
      elements.add(g.ptrTy) # ptr TNimType

    g.addStructFields(elements, mapper, typ.n, result)
  else:
    for tf in typ.kids:
      if tf.isEmptyType():
        continue

      let fieldTy = g.llStorageType(tf)
      let ep = addr elements
      discard g.addField(mapper, fieldTy, tf) do(pad: int):
        ep[].add(llvm.arrayType(g.primitives[tyUInt8], cuint pad))
      elements.add(fieldTy)

  let
    size = g.config.getSize(typ)
    tailPad = size - mapper.offset
    dl = g.m.getModuleDataLayout()
    maxABIAlignment = foldl(elements, max(a, dl.maxABIAlignment(b)[0].int), 0)

  if tailPad >= maxABIAlignment:
    elements.add(llvm.arrayType(g.primitives[tyUInt8], cuint tailPad))

  if tfUnion in typ.flags and elements.len > 0:
    result.structSetBody(g.unionStore(elements), packed)
  elif elements.len > 0:
    result.structSetBody(elements, packed)
  else:
    # cgen adds an empty dummy field in this case - is is needed for the memory
    # allocator to work correctly it seems - investigate
    result.structSetBody([g.primitives[tyUInt8]], packed)

  g.checkIncomplete(typ, result)

proc genObjectInit(g: LLGen, typ: PType, v: llvm.ValueRef, setType: bool = true)
proc localAlloca(
    g: LLGen, typ: PType, name: string, alignment = 0, init = false
): llvm.ValueRef =
  # Allocate the storage type (bool: i8), not the value type (bool: i1)
  let
    ty = g.llStorageType(typ)
    v = g.localAlloca(ty, name)
    alignment =
      if alignment > 0:
        alignment
      else:
        g.getBestAlign(typ, ty)

  v.setAlignment(cuint alignment)

  if init:
    g.withNoDebugLoc:
      g.buildStoreNull(ty, v)
      g.genObjectInit(typ, v)
  v

proc localAlloca(g: LLGen, sym: PSym, n: string = "", init = false): llvm.ValueRef =
  g.localAlloca(
    sym.typ,
    n & g.llName(sym),
    if sym.kind in {skLet, skVar, skField, skForVar}: sym.alignment else: 0,
    init,
  )

proc isDeepConstExprLL(n: PNode): bool =
  case n.kind
  of nkCharLit .. nkNilLit:
    true
  of nkExprEqExpr, nkExprColonExpr, nkHiddenStdConv, nkHiddenSubConv:
    isDeepConstExprLL(n[1])
  of nkCurly, nkBracket, nkPar, nkTupleConstr, nkObjConstr, nkClosure, nkRange:
    for i in ord(n.kind == nkObjConstr) ..< n.len:
      if not isDeepConstExprLL(n[i]):
        return false
    if n.typ.isNil:
      true
    else:
      let t = n.typ.skipTypes({tyGenericInst, tyDistinct, tyAlias, tySink, tyOwned})
      if t.kind in {tyRef, tyPtr} or tfUnion in t.flags:
        false
      elif t.kind == tyObject:
        var hasCase = isCaseObj(t.n)
        var obj = t
        while obj.baseClass != nil:
          obj = skipTypes(obj.baseClass, abstractPtrs)
          hasCase = hasCase or isCaseObj(obj.n)

        # TODO support case objects
        not hasCase
      else:
        true
  else:
    false

proc canMove(g: LLGen, n: PNode): bool =
  if n == nil:
    return false

  # From cgen
  if n.kind == nkBracket:
    # This needs to be kept consistent with 'const' seq code
    # generation!
    if not isDeepConstExprLL(n) or n.len == 0:
      if skipTypes(n.typ, abstractVarRange).kind == tySequence:
        return true
  elif n.kind in nkStrKinds and n.strVal.len == 0:
    # Empty strings are codegen'd as NIM_NIL so it's just a pointer copy
    return true

  n.kind in nkCallKinds

template withRecCase(n: PNode, ty: llvm.TypeRef, v: llvm.ValueRef, body: untyped) =
  let
    tags = n[0].sym
    tagTy {.inject.} = g.llStorageType(tags.typ)
    tagElement {.inject.} = g.addField(mapper, tagTy, tags)
    tagGEP {.inject.} =
      g.b.buildStructGEP2(ty, v, cuint tagElement, g.nn("vari.tag", v))
    tag {.inject.} = g.buildLoad2(tagTy, tagGEP)

  let discUnsigned = g.isUnsigned(tags.typ)

  let
    maxAlign = foldl(1 ..< n.len, max(a, g.maxAlign(n[b].lastSon)), 1)
    storeTy = g.lc.getTypeByName2(caseTypeName(ty, tags, 0))
    storeElement {.inject.} = g.addField(
      mapper, storeTy, g.m.getModuleDataLayout().aBISizeOfType(storeTy).int, maxAlign
    )
    storeGEP {.inject.} =
      g.b.buildStructGEP2(ty, v, cuint storeElement, g.nn("vari.branch", v))
    caseend = g.b.appendBasicBlockInContext(g.lc, g.nn("vari.tag.end", v))

  var hasElse = false

  for i in 1 ..< n.len:
    let
      branch {.inject.} = n[i]
      ctrue = g.b.appendBasicBlockInContext(g.lc, g.nn("vari.tag.true", branch))
      branchTy {.inject.} = g.lc.getTypeByName2(caseTypeName(ty, tags, i))

    if branch.kind == nkOfBranch:
      var length = branch.len
      for j in 0 .. length - 2:
        let cmp =
          if branch[j].kind == nkRange:
            let
              s = branch[j][0].intVal
              e = branch[j][1].intVal

              scmp = g.b.buildICmp(
                (if discUnsigned: llvm.IntUGE else: llvm.IntSGE),
                tag,
                tag.typeOfX().constInt(
                  s.culonglong, (if discUnsigned: llvm.False else: llvm.True)
                ),
                g.nn("vari.rng.s", branch),
              )
              ecmp = g.b.buildICmp(
                (if discUnsigned: llvm.IntULE else: llvm.IntSLE),
                tag,
                tag.typeOfX().constInt(
                  e.culonglong, (if discUnsigned: llvm.False else: llvm.True)
                ),
                g.nn("vari.tag.rng.e", branch),
              )

            g.b.buildAnd(scmp, ecmp, g.nn("vari.tag.rng.cmp", branch))
          else:
            let k = branch[j].intVal
            g.b.buildICmp(
              llvm.IntEQ,
              tag,
              tag.typeOfX().constInt(
                k.culonglong, (if discUnsigned: llvm.False else: llvm.True)
              ),
              g.nn("vari.tag.cmp", branch),
            )

        let cfalse = g.b.appendBasicBlockInContext(g.lc, g.nn("vari.tag.false", branch))
        discard g.b.buildCondBr(cmp, ctrue, cfalse)
        g.b.positionBuilderAtEnd(cfalse)
    else:
      hasElse = true
      discard g.b.buildBr(ctrue)

    let x = g.b.getInsertBlock()
    g.b.positionBuilderAtEnd(ctrue)

    var recMapper {.inject.} = FieldMapper(packed: mapper.packed)

    body

    discard g.b.buildBr(caseend)
    g.b.positionBuilderAtEnd(x)

  if not hasElse:
    discard g.b.buildBr(caseend)
  g.b.positionAndMoveToEnd(caseend)

proc genStrLit(g: LLGen, strVal: string): llvm.ValueRef =
  let lit =
    if strVal in g.strings:
      g.strings[strVal]
    else:
      let
        payload = g.constNimStringPayload(strVal)
        lit = g.m.addPrivateConstant(payload, g.nn(".str." & simplifyStr(strVal)))
      g.strings[strVal] = lit
      lit
  if optSeqDestructors in g.config.globalOptions:
    constNamedStruct(g.llStringType(), [g.constNimInt(strVal.len), lit])
  else:
    lit

proc genMarker(g: LLGen, typ: PType, v, op: llvm.ValueRef)

proc genMarkerFields(
    g: LLGen, mapper: var FieldMapper, n: PNode, ty: llvm.TypeRef, v, op: llvm.ValueRef
) =
  if n == nil:
    return
  case n.kind
  of nkRecList:
    for child in n:
      g.genMarkerFields(mapper, child, ty, v, op)
  of nkRecCase:
    withRecCase(n, ty, v):
      g.genMarkerFields(recMapper, branch.lastSon, branchTy, storeGEP, op)
  of nkSym:
    let field = n.sym
    if field.typ.isEmptyType():
      return

    g.debugUpdateLoc(field)
    let
      element = g.addField(mapper, g.llStorageType(field.typ), field)
      gep = g.b.buildStructGEP2(ty, v, cuint element, g.nn("mk", field))
    g.genMarker(field.typ, gep, op)
  else:
    g.config.internalError(n.info, "genMarker()")

proc genMarker(g: LLGen, typ: PType, v, op: llvm.ValueRef) =
  if typ == nil:
    return
  let
    typ = typ.skipTypes(irrelevantForBackend)
    ty = g.llType(typ)
  case typ.kind
  of tyArray:
    let arraySize = g.constNimInt(g.config.lengthOrd(typ[0]))

    g.withLoop(arraySize, "mk.arr"):
      var gep =
        if ty.getTypeKind == llvm.ArrayTypeKind:
          g.b.buildInboundsGEP2(ty, v, [g.gep0, i], g.nn("while.data"))
        else:
          g.b.buildInboundsGEP2(ty, v, [i], g.nn("while.data"))

      g.genMarker(typ[1], gep, op)
  of tyObject:
    var mapper = FieldMapper(packed: tfPacked in typ.flags)
    if typ[0] != nil: # Skip super type field
      let supTyp = typ[0].skipTypes(skipPtrs)
      discard g.addField(mapper, g.llStorageType(supTyp), supTyp)
      g.genMarker(supTyp, v, op)
    elif typ.hasMTypeField: # Skip m_type in inheritable root object
      discard g.addField(mapper, ty, int(g.ptrBits div 8), int(g.ptrBits div 8))

    # TODO what if there's a pointer hiding in a union?
    if typ.n != nil and tfUnion notin typ.flags:
      g.genMarkerFields(mapper, typ.n, ty, v, op)
  of tyTuple:
    var mapper = FieldMapper(packed: tfPacked in typ.flags)
    for i, tf in typ.ikids:
      if tf.isEmptyType():
        continue
      let
        element = g.addField(mapper, g.llStorageType(tf), tf)
        gep = g.b.buildStructGEP2(ty, v, cuint element, g.nn("mk.tuple.field" & $i, v))
      g.genMarker(tf, gep, op)
  of tyRef, tySequence:
    let vl = g.buildLoad2(ty, v)
    discard g.callCompilerProc("nimGCVisit", [vl, op])
  of tyString:
    if tfHasAsgn notin typ.flags:
      let vl = g.buildLoad2(ty, v)
      discard g.callCompilerProc("nimGCVisit", [vl, op])
  of tyProc:
    if typ.callConv == ccClosure:
      let
        ve = g.buildClosureEnvGEP(v)
        vel = g.buildLoad2(g.ptrTy, ve)
      discard g.callCompilerProc("nimGCVisit", [vel, op])
  else:
    discard

proc genMarkerSeq(g: LLGen, typ: PType, v, op: llvm.ValueRef) =
  if typ.elemType.kind == tyEmpty:
    return

  let
    seqTy = g.llSeqPayloadType(typ)
    seqlen = g.loadNimSeqLen(v)

  g.withLoop(seqlen, "mk.seq"):
    let gep = g.buildNimSeqDataGEP(seqTy, v, i)
    g.genMarker(typ[0], gep, op)

proc genMarkerProcBody(g: LLGen, f: llvm.ValueRef, typ: PType) =
  let llf = g.newLLFunc(f, nil)
  if g.d != nil:
    llf.ds = g.debugFunction(typ.sym, [nil, g.dtypes[tyPointer], g.dtypes[tyInt]], f)

  g.withFunc(llf):
    g.debugUpdateLoc(typ.sym)

    g.withBlock(g.section(g.f, secBody)):
      var v = f.getFirstParam()
      v.setValueName("v")
      let op = v.getNextParam()
      op.setValueName("op")

      let vs = g.localAlloca(v.typeOfX(), g.nn("mkr.vs", v))
      discard g.buildStore(v, vs)

      let ops = g.localAlloca(op.typeOfX(), g.nn("mkr.ops", op))
      discard g.buildStore(op, ops)

      if g.d != nil:
        let
          dt =
            if typ.kind == tySequence:
              g.debugType(typ)
            else:
              g.d.dIBuilderCreatePointerType(
                g.debugType(typ.elemType), g.ptrBits, g.ptrBits, ""
              )
          (df, line) = g.debugGetLine(typ.sym)
          vd = g.d.dIBuilderCreateParameterVariable(
            llf.ds, $v.getValueName(), 1, df, line, dt, false, 0
          )
        discard g.d.dIBuilderInsertDeclareRecordAtEnd(
          vs,
          vd,
          g.d.dIBuilderCreateExpression(nil, 0),
          valueAsMetadata(g.b.getCurrentDebugLocation()),
          g.b.getInsertBlock(),
        )

        let opd = g.d.dIBuilderCreateParameterVariable(
          llf.ds, $op.getValueName(), 2, df, line, g.dtypes[tyInt], false, 0
        )
        discard g.d.dIBuilderInsertDeclareRecordAtEnd(
          ops,
          opd,
          g.d.dIBuilderCreateExpression(nil, 0),
          valueAsMetadata(g.b.getCurrentDebugLocation()),
          g.b.getInsertBlock(),
        )

      if typ.kind == tySequence:
        g.genMarkerSeq(typ, v, op)
      else:
        g.genMarker(typ[0], v, op)

      g.f.sections[secLastBody] = g.b.getInsertBlock()

    g.withBlock(g.section(g.f, secReturn)):
      discard g.b.buildRetVoid()

    g.finalize()

proc genMarkerProc(g: LLGen, typ: PType, sig: SigHash): llvm.ValueRef =
  if g.config.selectedGC < gcMarkAndSweep:
    return

  let
    typ = typ.skipTypes(abstractInstOwned)
    name = "Marker_" & g.llName(typ, sig)
    ft = llvm.functionType(g.voidTy, [g.ptrTy, g.intTy], false)

  if sig in g.markers:
    return g.refFunction(g.markers[sig], name, ft)

  result = g.addNimFunction(name, ft)
  g.markers[sig] = result

  result.setLinkage(g.defaultFunctionLinkage())

  # Can't generate body yet - some magics might not yet exist
  g.markerBody.add((result, typ))

proc genGlobalMarkerProc(g: LLGen, sym: PSym, v: llvm.ValueRef): llvm.ValueRef =
  let
    name = ".marker.g." & g.llName(sym)
    ft = llvm.functionType(g.voidTy, @[], false)

  if sym.id in g.gmarkers:
    return g.refFunction(g.gmarkers[sym.id], name, ft)

  result = g.addNimFunction(name, ft)
  g.gmarkers[sym.id] = result

  result.setLinkage(g.defaultFunctionLinkage())

  let f = g.newLLFunc(result, nil)

  if g.d != nil:
    f.ds = g.debugFunction(sym, [], result)

  g.withFunc(f):
    g.debugUpdateLoc(sym)

    g.withBlock(g.section(g.f, secBody)):
      var v = v
      let typ = sym.typ.skipTypes(abstractInst)

      g.genMarker(typ, v, g.constNimInt(0))
      g.f.sections[secLastBody] = g.b.getInsertBlock()

    g.withBlock(g.section(g.f, secReturn)):
      discard g.b.buildRetVoid()

    g.finalize()

proc registerGcRoot(g: LLGen, sym: PSym, v: llvm.ValueRef) =
  if g.config.selectedGC in {gcMarkAndSweep, gcHooks, gcRefc} and
      optOwnedRefs notin g.config.globalOptions and sym.typ.containsGarbageCollectedRef() and
      sym.id notin g.gmarkers:
    g.gcRoots.add((sym, v))

proc genGcRegistrar(g: LLGen, sym: PSym, v: llvm.ValueRef) =
  # This is a bit backwards - better would be to rewrite nimRegisterGlobalMarker!
  if g.registrar.isNil:
    let
      name = ".nlvm.registrar"
      registrarType = llvm.functionType(g.voidTy, @[], false)
      registrar = g.addNimFunction(name, registrarType)

    registrar.setLinkage(g.defaultFunctionLinkage())

    g.ctors.add registrar

    let f = g.newLLFunc(registrar, nil)
    if g.d != nil:
      f.ds = g.debugFunction(nil, [], registrar)
    g.registrar = f

    g.withFunc(g.registrar):
      g.debugUpdateLoc(sym)
      g.withBlock(g.section(g.f, secReturn)):
        discard g.b.buildRetVoid()

  let prc = g.genGlobalMarkerProc(sym, v)

  g.withFunc(g.registrar):
    g.debugUpdateLoc(sym)
    g.withBlock(g.section(g.f, secBody)):
      if sfThread in sym.flags:
        discard g.callCompilerProc("nimRegisterThreadLocalMarker", [prc])
      else:
        discard g.callCompilerProc("nimRegisterGlobalMarker", [prc])

proc genTypeInfoInit(
    g: LLGen,
    t: PType,
    ntlt, lt: llvm.TypeRef,
    baseVar, nodeVar, finalizerVar, markerVar, deepcopyVar, typeInfoV2: llvm.ValueRef,
): llvm.ValueRef =
  let
    dl = g.m.getModuleDataLayout()
    sizeVar =
      if lt == nil:
        g.ni0
      else:
        g.constNimInt(dl.aBISizeOfType(lt).int)
    alignVar =
      if lt == nil:
        g.constNimInt(1)
      else:
        g.constNimInt(g.getBestAlign(t, lt))
    kind =
      if t.isObjLackingTypeField():
        tyPureObject
      elif t.kind == tyProc and t.callConv == ccClosure:
        tyTuple
      else:
        t.kind
    kindVar = g.constInt8(int8(ord(kind)))

  var flags = 0'i8
  if not containsGarbageCollectedRef(t):
    flags = flags or 1
  if not g.graph.canFormAcycle(t) or (t.kind == tyProc and t.callConv == ccClosure):
    flags = flags or 2
  if t.kind == tyEnum:
    var hasHoles = false
    for i in 0 .. t.len - 1:
      let n = t.n[i].sym
      # why isn't tfEnumHasHoles always set? is it ever set at all?
      if n.position != i or tfEnumHasHoles in t.flags:
        hasHoles = true
    if hasHoles:
      # C gen overwrites flags in this case!
      flags = 1 shl 2

  let flagsVar = g.constInt8(flags)

  var values = @[
    sizeVar, alignVar, kindVar, flagsVar, baseVar, nodeVar, finalizerVar, markerVar,
    deepcopyVar,
  ]

  if isDefined(g.config, "nimSeqsV2"):
    values.add(if typeInfoV2 == nil: g.nullPtr else: typeInfoV2)
  if isDefined(g.config, "nimTypeNames"):
    var typename = typeToString(if t.typeInst != nil: t.typeInst else: t, preferName)
    if typename == "ref object" and t.skipTypes(skipPtrs).sym != nil:
      typename = "anon ref object from " & g.config $ t.skipTypes(skipPtrs).sym.info
    let lltn = g.constCStringPtr(typename)
    values.add([lltn, g.nullPtr, g.ni0, g.ni0])

  llvm.constNamedStruct(ntlt, values)

proc genNodeInfo(g: LLGen, typ: PType): llvm.ValueRef
proc genObjectNodeInfo(g: LLGen, typ: PType, n: PNode, suffix: string): llvm.ValueRef
proc genTypeInfo(g: LLGen, typ: PType): llvm.ValueRef
proc genTypeInfoV1(g: LLGen, typ: PType, typeInfoV2: llvm.ValueRef = nil): llvm.ValueRef

proc constNimNode(
    g: LLGen,
    kind: int8,
    offset: llvm.ValueRef = nil,
    typ: llvm.ValueRef = nil,
    name: string = "",
    nodesLen: int = 0,
    nodesVal: llvm.ValueRef = nil,
): llvm.ValueRef =
  let tnn = g.llMagicType("TNimNode")

  llvm.constNamedStruct(
    tnn,
    [
      g.constInt8(kind),
      if offset.isNil: g.ni0 else: offset,
      if typ.isNil: g.nullPtr else: typ,
      if name == "":
        g.nullPtr
      else:
        g.constCStringPtr(name),
      g.constNimInt(nodesLen), # Discriminator table has extra nodes entry!
      if nodesVal.isNil: g.nullPtr else: nodesVal,
    ],
  )

proc constNimNodeNone(g: LLGen, length: int): llvm.ValueRef =
  g.constNimNode(0, nodesLen = length)

proc constNimNodeSlot(
    g: LLGen, offset, typeInfo: llvm.ValueRef, name: string
): llvm.ValueRef =
  g.constNimNode(1, offset, typeInfo, name)

proc constNimNodeList(
    g: LLGen, typName: string, nodes: openArray[llvm.ValueRef]
): llvm.ValueRef =
  let nodesVal =
    if nodes.len == 0:
      g.nullPtr
    else:
      g.m.addPrivateConstant(constArray(g.ptrTy, nodes), g.nn(".nodes." & typName))

  g.constNimNode(2, nodesLen = nodes.len, nodesVal = nodesVal)

proc constNimNodeCase(
    g: LLGen,
    offset, typeInfo: llvm.ValueRef,
    name: string,
    nodesLen: int,
    nodesVal: llvm.ValueRef,
): llvm.ValueRef =
  g.constNimNode(3, offset, typeInfo, name, nodesLen, nodesVal)

proc genDiscTable(
    g: LLGen, typ: PType, typName: string, sym: PSym, n: PNode, suffix: string
): llvm.ValueRef =
  if sym.id in g.discTables:
    return g.discTables[sym.id]

  let variants = g.config.lengthOrd(sym.typ).toInt

  var nodes = newSeq[llvm.ValueRef](variants + 1)

  for i in 1 ..< n.len:
    let b = n[i]
    let bi = g.genObjectNodeInfo(typ, b.lastSon, suffix & "." & $i)
    case b.kind
    of nkOfBranch:
      for j in 0 .. b.len - 2:
        if b[j].kind == nkRange:
          for a in getOrdValue(b[j][0]).toInt() .. getOrdValue(b[j][1]).toInt():
            nodes[a] = bi
        else:
          nodes[getOrdValue(b[j]).toInt] = bi
    else:
      nodes[variants] = bi

  # fill in holes or last element when there's no else
  for n in nodes.mitems():
    if n.isNil:
      n = g.nullPtr

  result = g.m.addPrivateConstant(
    constArray(g.ptrTy, nodes), g.nn(".discr." & typName & "." & sym.name.s)
  )
  g.discTables[sym.id] = result

proc genObjectNodeInfoInit(
    g: LLGen, typ: PType, typName: string, n: PNode, suffix: string
): llvm.ValueRef =
  case n.kind
  of nkRecList:
    if n.len == 1:
      g.genObjectNodeInfoInit(typ, typName, n[0], suffix)
    else:
      var fields: seq[ValueRef] = @[]
      for i in 0 ..< n.len:
        fields.add(g.genObjectNodeInfo(typ, n[i], suffix & "." & $i))
      g.constNimNodeList(typName, fields)
  of nkRecCase:
    let tags = n[0].sym
    let variants = g.config.lengthOrd(tags.typ).toInt
    g.constNimNodeCase(
      g.constOffsetOf(typ, tags),
      g.genTypeInfoV1(tags.typ),
      tags.name.s,
      variants,
      g.genDiscTable(typ, typName, tags, n, suffix),
    )
  of nkSym:
    let field = n.sym
    g.constNimNodeSlot(
      g.constOffsetOf(typ, field), g.genTypeInfoV1(field.typ), field.name.s
    )
  else:
    g.config.internalError(n.info, "genObjectNodeInfoInit")
    raiseAssert "genObjectNodeInfoInit"

proc genObjectNodeInfo(g: LLGen, typ: PType, n: PNode, suffix: string): llvm.ValueRef =
  let sig = hashType(typ, g.config)
  if sig in g.nodeInfos and len(suffix) == 0:
    return g.nodeInfos[sig]

  let
    typName = g.llName(typ, sig)
    name = ".nodeinfo." & typName & suffix
    init = g.genObjectNodeInfoInit(typ, typName, n, suffix)

  result = g.m.addPrivateConstant(init, name)
  if len(suffix) == 0:
    g.nodeInfos[sig] = result

proc genTupleNodeInfoInit(g: LLGen, t: PType): llvm.ValueRef =
  var fields: seq[ValueRef] = @[]

  let sig = hashType(t, g.config)
  let typName = g.llName(t, sig)
  let prefix = ".nodeinfo." & typName & "."

  for i, tf in t.ikids:
    if tf.isEmptyType():
      continue

    let
      name = prefix & $i
      offset = constPtrToInt(
        constGEP2(g.llType(t), g.nullPtr, [g.gep0, g.constGEPIdx(i)]),
        g.primitives[tyInt],
      )
      init = g.constNimNodeSlot(offset, g.genTypeInfoV1(tf), "Field" & $i)
      field = g.m.addPrivateConstant(init, name)

    fields.add(field)

  g.constNimNodeList(typName, fields)

proc genTupleNodeInfo(g: LLGen, t: PType): llvm.ValueRef =
  let sig = hashType(t, g.config)
  if sig in g.nodeInfos:
    return g.nodeInfos[sig]

  let
    name = ".nodeinfo." & g.llName(t, sig)
    init = g.genTupleNodeInfoInit(t)

  result = g.m.addPrivateConstant(init, name)
  g.nodeInfos[sig] = result

proc genEnumNodeInfoInit(g: LLGen, t: PType, typName: string): llvm.ValueRef =
  let prefix = ".nodeinfo." & typName & "."

  var fields: seq[ValueRef] = @[]
  for i in 0 ..< t.n.len:
    let
      name = prefix & $i
      n = t.n[i].sym
      fieldName = if n.ast == nil: n.name.s else: n.ast.strVal
      # type info not needed for enum members
      init = g.constNimNodeSlot(g.constNimInt(n.position), nil, fieldName)
      field = g.m.addPrivateConstant(init, name)

    fields.add(field)

  g.constNimNodeList(typName, fields)

  # TODO c gen sets ntfEnumHole as well on TNimType after generating TNimNode.. odd.

proc genEnumNodeInfo(g: LLGen, t: PType): llvm.ValueRef =
  let sig = hashType(t, g.config)
  if sig in g.nodeInfos:
    return g.nodeInfos[sig]

  let
    typName = g.llName(t, sig)
    name = ".nodeinfo." & typName
    init = g.genEnumNodeInfoInit(t, typName)

  result = g.m.addPrivateConstant(init, name)
  g.nodeInfos[sig] = result

proc genSetNodeInfoInit(g: LLGen, t: PType): llvm.ValueRef =
  g.constNimNodeNone(g.config.firstOrd(t).toInt)

proc genSetNodeInfo(g: LLGen, t: PType): llvm.ValueRef =
  let sig = hashType(t, g.config)
  if sig in g.nodeInfos:
    return g.nodeInfos[sig]

  let
    name = ".nodeinfo." & g.llName(t, sig)
    init = g.genSetNodeInfoInit(t)

  result = g.m.addPrivateConstant(init, name)
  g.nodeInfos[sig] = result

proc fakeclosureTy(g: LLGen, owner: PSym): PType =
  # proc + env ref
  result = newType(tyTuple, g.idgen, owner)
  result.rawAddSon(newType(tyPointer, g.idgen, owner))
  var r = newType(tyRef, g.idgen, owner)
  let obj = createObj(g.graph, g.idgen, owner, owner.info, final = false)
  r.rawAddSon(obj)
  result.rawAddSon(r)

proc genNodeInfo(g: LLGen, typ: PType): llvm.ValueRef =
  case typ.kind
  of tyObject:
    g.genObjectNodeInfo(typ, typ.n, "")
  of tyTuple:
    g.genTupleNodeInfo(typ)
  of tyEnum:
    g.genEnumNodeInfo(typ)
  of tySet:
    g.genSetNodeInfo(typ)
  of tyProc:
    if typ.callConv == ccClosure:
      g.genTupleNodeInfo(g.fakeclosureTy(typ.owner))
    else:
      g.nullPtr # ptr TNimNode
  else:
    g.nullPtr # ptr TNimNode

proc genTypeInfoV1Base(g: LLGen, typ: PType): llvm.ValueRef =
  if typ.kind == tyArray:
    g.genTypeInfoV1(typ[1])
  elif typ.kind in {
    tyUncheckedArray, tySequence, tyRef, tyPtr, tyRange, tySet, tyObject
  } and typ.len > 0 and typ[0] != nil:
    let base =
      if typ.kind == tyObject:
        typ[0].skipTypes(skipPtrs)
      else:
        typ[0]

    if typ.kind == tyPtr and base.kind == tyObject and incompleteType(base):
      g.nullPtr
    else:
      g.genTypeInfoV1(base)
  else:
    g.nullPtr # g.llMagicType("TNimType").pointerType().constNull()

proc genDeepCopyHook(g: LLGen, typ: PType): llvm.ValueRef =
  ## Generate the =deepCopy proc for the given type and return its address
  ## wrapped in the TNimType.deepcopy signature: proc (p: pointer): pointer
  var op = getAttachedOp(g.graph, typ, attachedDeepCopy)
  if op == nil:
    op = getAttachedOp(g.graph, typ.skipTypes(skipPtrs), attachedDeepCopy)
  if op != nil and getBody(g.graph, op).len > 0:
    if op.typ == nil or op.typ.callConv != ccNimCall:
      g.config.internalError(
        op.name.s & " needs to have the 'nimcall' calling convention"
      )
    # Generate the =deepCopy proc body and get its LLVM value
    let actualFn = g.genFunctionWithBody(op).v
    # Cast to the deepcopy signature: proc (p: pointer): pointer {.nimcall.}
    g.b.buildPointerCast(actualFn, g.ptrTy, g.nn("deepcopy_cast"))
  else:
    g.nullPtr

proc genTypeInfoV1(
    g: LLGen, typ: PType, typeInfoV2: llvm.ValueRef = nil
): llvm.ValueRef =
  let
    typ = typ.skipTypes(irrelevantForBackend + tyUserTypeClasses)
    sig = hashType(typ, g.config)
  if sig in g.typeInfos:
    let ti = g.typeInfos[sig]

    if typeInfoV2 != nil:
      let init = getInitializer(ti)
      if init.getAggregateElement(8).isNull() == llvm.True:
        var values = @[
          init.getAggregateElement(0),
          init.getAggregateElement(1),
          init.getAggregateElement(2),
          init.getAggregateElement(3),
          init.getAggregateElement(4),
          init.getAggregateElement(5),
          init.getAggregateElement(6),
          init.getAggregateElement(7),
          init.getAggregateElement(8),
          typeInfoV2,
        ]

        if isDefined(g.config, "nimTypeNames"):
          values.add init.getAggregateElement(10)

        ti.setInitializer(llvm.constNamedStruct(init.typeOfX(), values))
    return g.typeInfos[sig]

  let name = ".typeinfo." & g.llName(typ, sig)

  p("genTypeInfoV1", typ, g.depth + 1)

  let
    ntlt = g.llMagicType("TNimType")
    lt =
      if typ.kind == tyEmpty:
        nil
      else:
        g.llType(typ)
    els = ntlt.getStructElementTypes()

  result =
    if isDefined(g.config, "nimTypeNames"):
      # nimTypeNames also includes counters for number of allocations, meaning
      # the type info is written to :O
      let x = g.m.addGlobal(ntlt, name)
      x.setLinkage(llvm.PrivateLinkage)
      x
    else:
      g.m.addPrivateConstant(ntlt, name)

  if g.d != nil:
    let
      sym = typ.sym
      dt = g.debugMagicType("TNimType")
      (df, line) = g.debugGetLine(sym)

    let gve = g.d.dIBuilderCreateGlobalVariableExpression(
      g.dcu,
      name,
      "",
      df,
      line,
      dt,
      false,
      dIBuilderCreateExpression(g.d, nil, 0),
      nil,
      0,
    )
    result.nimSetMetadataGlobal(g.dbgKind, g.lc.metadataAsValue(gve))

  g.typeInfos[sig] = result

  let
    baseVar = g.genTypeInfoV1Base(typ)
    nodeVar = g.genNodeInfo(typ)
    finalizerVar = els[6].constNull()
    markerVar =
      if typ.kind in {tySequence, tyRef}:
        let tmp = g.genMarkerProc(typ, sig)
        if tmp == nil:
          els[7].constNull()
        else:
          tmp
      else:
        els[7].constNull()
    deepcopyVar = g.genDeepCopyHook(typ)

  result.setInitializer(
    g.genTypeInfoInit(
      typ, ntlt, lt, baseVar, nodeVar, finalizerVar, markerVar, deepcopyVar, typeInfoV2
    )
  )

proc genTypeInfo2Name(g: LLGen, t: PType): string =
  var res = "|"
  var it = t
  while it != nil:
    it = it.skipTypes(skipPtrs)
    if it.sym != nil and tfFromGeneric notin it.flags:
      var m = it.sym.owner
      while m != nil and m.kind != skModule:
        m = m.owner
      if m == nil or sfSystemModule in m.flags:
        # produce short names for system types:
        res.add it.sym.name.s
      else:
        var p = m.owner
        if p != nil and p.kind == skPackage:
          res.add p.name.s & "."
        res.add m.name.s & "."
        res.add it.sym.name.s
    else:
      res.add $hashType(it, g.config)
    res.add "|"
    it = it[0]
  res

proc isTrivialProc(g: ModuleGraph, s: PSym): bool {.inline.} =
  getBody(g, s).len == 0

proc genHook(g: LLGen, t: PType, op: TTypeAttachedOp): llvm.ValueRef =
  let theProc = getAttachedOp(g.graph, t, op)
  if theProc != nil and not isTrivialProc(g.graph, theProc):
    # the prototype of a destructor is ``=destroy(x: var T)`` and that of a
    # finalizer is: ``proc (x: ref T) {.nimcall.}``. We need to check the calling
    # convention at least:
    if theProc.typ == nil or theProc.typ.callConv != ccNimCall:
      g.config.internalError(
        theProc.name.s & " needs to have the 'nimcall' calling convention"
      )

    g.genFunctionWithBody(theProc).v
  else:
    g.nullPtr

proc getObjDepth(t: PType): int16 =
  var x = t
  result = -1
  while x != nil:
    x = skipTypes(x, skipPtrs)
    x = x[0]
    inc(result)

proc genDisplayElem(d: MD5Digest): uint32 =
  result = 0
  for i in 0 .. 3:
    result += uint32(d[i])
    result = result shl 8

proc genDisplay(g: LLGen, t: PType, depth: int): llvm.ValueRef =
  var x = t
  var seqs = newSeq[llvm.ValueRef](depth + 1)
  var i = 0
  while x != nil:
    x = skipTypes(x, skipPtrs)
    seqs[seqs.len - i - 1] =
      g.constUInt32(genDisplayElem(MD5Digest(hashType(x, g.config))))
    x = x[0]
    inc i

  let init = llvm.constArray(g.primitives[tyUInt32], seqs)
  g.m.addPrivateConstant(init, g.nn(".display." & g.llName(t, hashType(t, g.config))))

proc genTypeInfoV2(g: LLGen, typ: PType): llvm.ValueRef =
  let
    origType = typ
    # distinct types can have their own destructors
    typ = typ.skipTypes(irrelevantForBackend + tyUserTypeClasses - {tyDistinct})
    sig = hashType(origType, g.config)

  if sig in g.typeInfosV2:
    return g.typeInfosV2[sig]

  var flags = 0
  if not g.graph.canFormAcycle(typ):
    flags = flags or 1
  let
    hasNames =
      g.config.isDefined("nimTypeNames") or g.config.isDefined("nimArcIds") or
      g.config.isDefined("nimOrcLeakDetector")
    dl = g.m.getModuleDataLayout()
    lt = g.llType(typ)
    destroyImpl = g.genHook(typ, attachedDestructor)
    sizeVar =
      if lt == nil:
        g.ni0
      else:
        g.constNimInt(dl.aBISizeOfType(lt).int)
    alignVar =
      if lt == nil:
        g.constInt16(1)
      else:
        g.constInt16(g.getBestAlign(typ, lt).int16)
    depth =
      if typ.kind == tyObject:
        getObjDepth(typ)
      else:
        -1
    depthVar = g.constInt16(depth)
    displayVar =
      if depth >= 0:
        g.genDisplay(typ, depth)
      else:
        g.nullPtr
    nameVar =
      if hasNames and typ.kind in {tyObject, tyDistinct}:
        if incompleteType(typ):
          g.config.internalError(
            "request for RTTI generation for incomplete object: " & typeToString(typ)
          )
        g.constCStringPtr(g.genTypeInfo2Name(typ))
      else:
        g.nullPtr
    traceImpl = g.genHook(typ, attachedTrace)
    v1Var =
      if typ.kind == tyObject and typ.len > 0 and typ[0] != nil and
          optEnableDeepCopy in g.config.globalOptions:
        g.genTypeInfoV1(typ, result)
      else:
        g.nullPtr
    flagsVar = g.constNimInt(flags)

  var values = @[destroyImpl, sizeVar, alignVar, depthVar, displayVar]
  if hasNames:
    values.add nameVar
  values.add [traceImpl, v1Var, flagsVar]
  if isDefined(g.config, "gcDestructors"):
    values.add constArray(g.ptrTy, [])

  let
    nimTypeTy = g.llMagicType("TNimTypeV2")
    name = ".typeinfoV2." & g.llName(origType, sig)
    init = llvm.constNamedStruct(nimTypeTy, values)

  result = g.m.addPrivateConstant(init, name)
  g.typeInfosV2[sig] = result

proc genTypeInfo(g: LLGen, typ: PType): llvm.ValueRef =
  if optTinyRtti in g.config.globalOptions:
    g.genTypeInfoV2(typ)
  else:
    g.genTypeInfoV1(typ)

proc llPassAsPtr(g: LLGen, s: PSym, retType: PType): bool =
  # We strive to replicate a similar parameter passing strategy as Nim
  # because for FFI in particular, existing code implicitly tends to depend on
  # the details herein - see also ccgIntroducedPtr

  let pt = s.typ.skipTypes(typedescInst + tyUserTypeClasses)

  if tfByRef in pt.flags:
    true
  elif tfByCopy in pt.flags:
    # Hack to work around jmp_buf being an array but represented as an object
    # in the std lib
    if $s.typ.sym.loc.snippet == "jmp_buf": true else: false
  elif s.position == 0 and retType != nil and retType.kind == tyLent:
    not (pt.kind in {tyVar, tyOpenArray, tyVarargs, tyRef, tyPtr, tyPointer}) or
      pt.kind == tySet and g.llType(pt).getTypeKind() != IntegerTypeKind
  else:
    case pt.kind
    of tyObject:
      if s.typ.sym != nil and sfForward in s.typ.sym.flags:
        # forwarded objects are *always* passed by pointers for consistency!
        true
      elif s.typ.kind == tySink and
          g.config.selectedGC notin {gcArc, gcAtomicArc, gcOrc, gcHooks}:
        false
      elif (optByRef in s.options) or
          (getSize(g.config, pt) > g.config.target.floatSize * 3):
        true # requested anyway
      elif retType != nil and retType.kind == tyLent:
        true
      elif (tfFinal in pt.flags) and (pt[0] == nil):
        false # no need, because no subtyping possible
      else:
        true
          # ordinary objects are always passed by reference,
          # otherwise casting doesn't work
    of tyTuple:
      if retType != nil and retType.kind == tyLent:
        true
      else:
        (getSize(g.config, pt) > g.config.target.floatSize * 3) or
          (optByRef in s.options)
    of tyArray, tyUncheckedArray:
      true
    of tyOpenArray, tyVarargs:
      false
    of tySet:
      let size = g.config.getSize(pt).cuint
      size > 8
    of tyProc:
      pt.callConv == ccClosure
    else:
      false

proc isForeignProc(s: PSym): bool =
  lfDynamicLib in s.loc.flags or sfImportc in s.flags or lfNoDecl in s.loc.flags

proc llProcParamType(g: LLGen, s: PSym, retType: PType, foreign = false): llvm.TypeRef =
  if g.llPassAsPtr(s, retType):
    g.ptrTy # g.llType(s.typ).pointerType
  else:
    let t = g.llType(s.typ)
    # In the C ABI, integer arguments smaller than `int` are promoted to
    # `int` (and enums are passed as `int`); only widen the declared
    # parameter type for foreign procs so the caller zeroes the upper
    # bits of the register. A C bool is a byte, not an i1.
    # Value parameters only: a `var`/`lent bool` is passed as a pointer
    # to the byte, not as the byte itself (see isBoolValueType)
    if foreign and isBoolValueType(s.typ):
      g.int8Ty
    elif foreign and t.getTypeKind() == llvm.IntegerTypeKind and t.getIntTypeWidth() < 32 and
        s.typ.skipTypes({tyVar, tyLent, tySink}).kind != tyChar:
      llvm.intTypeInContext(g.lc, 32)
    else:
      t

proc paramStorageLoc(param: PSym): TStorageLoc =
  if param.typ.skipTypes({tyVar, tyTypeDesc, tyLent}).kind notin
      {tyArray, tyOpenArray, tyUncheckedArray, tyVarargs}: OnStack else: OnUnknown

proc llProcType(
    g: LLGen, typ: PType, closure = false, sret = true, foreign = false
): llvm.TypeRef =
  var retType =
    if typ[0] == nil:
      g.voidTy
    elif sret:
      g.llType(typ[0])
    else:
      g.cRetLLType(typ[0])
  # A C function returning a bool returns a byte
  if foreign and typ[0] != nil and isBoolValueType(typ[0]):
    retType = g.int8Ty
  var argTypes = newSeq[llvm.TypeRef]()

  if sret and g.isInvalidReturnType(typ[0]):
    argTypes.add(g.ptrTy) # retType.pointerType()
    if typ[0].sym != nil:
      incl(typ[0].sym.locImpl.flags, lfIndirect)
      typ[0].sym.locImpl.storage = OnUnknown
    retType = g.voidTy

  for param in typ.procParams():
    fillLocOf(param.sym, locParam, param, param.sym.paramStorageLoc)

    if g.llPassAsPtr(param.sym, typ[0]):
      incl(param.sym.locImpl.flags, lfIndirect)
      param.sym.locImpl.storage = OnUnknown

    let symTyp = param.sym.typ.skipTypes({tyGenericInst})
    if skipTypes(symTyp, {tyVar, tyLent, tySink}).kind in {tyOpenArray, tyVarargs}:
      if symTyp.kind in {tyVar, tyLent}:
        param.sym.locImpl.storage = OnUnknown
      # In call arguments, we'll split `.openArray` into its constituent parts
      # to match the cgen - then we'll reconstruct the .openArray in the
      # function preamble - in the cgen, this is called "reification" but
      # is done in a slightly different manner
      argTypes.add(g.ptrTy)
      argTypes.add(g.intTy)
    else:
      let at = g.llProcParamType(param.sym, typ[0], foreign)
      argTypes.add(at)

  if closure:
    argTypes.add(g.ptrTy) # environment

  llvm.functionType(retType, argTypes, tfVarArgs in typ.flags)

proc fieldIndexFields(
    g: LLGen,
    mapper: var FieldMapper,
    n: PNode,
    ty: llvm.TypeRef,
    sym: PSym,
    union: bool,
    matchByName: bool,
): seq[FieldPath] =
  case n.kind
  of nkRecList:
    for child in n:
      result = g.fieldIndexFields(mapper, child, ty, sym, union, matchByName)
      if result.len > 0:
        return
  of nkRecCase:
    assert not union, "case + union not supported"
    let
      tags = n[0].sym
      tagTy = g.llStorageType(tags.typ)
      tagElement = g.addField(mapper, tagTy, tags)

    let tagMatch =
      if matchByName:
        tags.name.s == sym.name.s
      else:
        tags.itemId == sym.itemId or matchesDerivedFieldId(tags.itemId, sym.itemId)
    if tagMatch:
      return @[FieldPath((n, ty, tagElement, tagTy))]

    let
      dl = g.m.getModuleDataLayout()
      storeName = caseTypeName(ty, tags, 0)
      storeTy = g.lc.getTypeByName2(storeName)
      maxAlign = foldl(1 ..< n.len, max(a, g.maxAlign(n[b].lastSon)), 1)
      storeElement =
        g.addField(mapper, storeTy, dl.aBISizeOfType(storeTy).int, maxAlign)

    for j in 1 ..< n.len:
      var recMapper = FieldMapper(packed: mapper.packed)
      let
        variantTy = g.lc.getTypeByName2(caseTypeName(ty, tags, j))
        inRec = g.fieldIndexFields(
          recMapper, n[j].lastSon, variantTy, sym, false, matchByName
        )
      if inRec.len > 0:
        return @[FieldPath((n, ty, storeElement, variantTy))] & inRec
  of nkSym:
    let field = n.sym
    if field.typ.isEmptyType():
      return @[]

    let element = g.addField(mapper, g.llStorageType(field.typ), field)

    let fieldMatch =
      if matchByName:
        field.name.s == sym.name.s
      else:
        field.itemId == sym.itemId or matchesDerivedFieldId(field.itemId, sym.itemId)
    if fieldMatch:
      if union:
        return @[FieldPath((n, ty, 0, g.llType(field.typ)))]

      return @[FieldPath((n, ty, element, nil))]
  else:
    g.config.internalError(n.info, "Unhandled field index")
  return @[]

proc fieldIndex(g: LLGen, typ: PType, sym: PSym, matchByName = false): seq[FieldPath] =
  let
    typ = typ.skipTypes(skipPtrs)
    ty = g.llType(typ)

  assert typ.kind in {tyObject, tyTuple}, $typ

  var mapper = FieldMapper(packed: tfPacked in typ.flags)
  if typ.kind != tyTuple:
    if typ.baseClass != nil:
      # Look in base types first
      let supTyp = typ.baseClass.skipTypes(skipPtrs)
      discard g.addField(mapper, g.llStorageType(supTyp), supTyp)
      let s = g.fieldIndex(supTyp, sym, matchByName)
      if s.len > 0:
        return @[FieldPath((typ.n, ty, 0, nil))] & s
    elif typ.hasMTypeField: # Skip m_type in inheritable root object
      discard g.addField(mapper, g.ptrTy, int(g.ptrBits div 8), int(g.ptrBits div 8))

  let own =
    g.fieldIndexFields(mapper, typ.n, ty, sym, tfUnion in typ.flags, matchByName)
  if own.len > 0:
    return own
  if matchByName:
    return @[]

  # Fallback: match by name (symbol copies from other module instances)
  var mapper2 = FieldMapper(packed: tfPacked in typ.flags)
  if typ.kind != tyTuple:
    if typ.baseClass != nil:
      let supTyp = typ.baseClass.skipTypes(skipPtrs)
      discard g.addField(mapper2, g.llStorageType(supTyp), supTyp)
      let s = g.fieldIndex(supTyp, sym, true)
      if s.len > 0:
        return @[FieldPath((typ.n, ty, 0, nil))] & s
    elif typ.hasMTypeField:
      discard g.addField(mapper2, g.ptrTy, int(g.ptrBits div 8), int(g.ptrBits div 8))
  g.fieldIndexFields(mapper2, typ.n, ty, sym, tfUnion in typ.flags, true)

proc rootIndex(g: LLGen, typ: PType): seq[llvm.ValueRef] =
  let zero = g.gep0
  result = @[zero]
  var t = skipTypes(typ, abstractInst)
  while t.kind in {tyVar, tyPtr, tyRef, tyLent}:
    result = result & @[zero]
    t = skipTypes(t.elementType, typedescInst)

  while t.kind == tyObject and t.baseClass != nil:
    result = result & @[zero]
    t = skipTypes(t.baseClass, skipPtrs)

  if t.isObjLackingTypeField():
    # TODO why is this check in the generator???
    g.config.internalError("no 'of' operator available for pure objects")

proc excNameIndex(g: LLGen, typ: PType): seq[llvm.ValueRef] =
  g.rootIndex(typ)[0 ..^ 2] & g.constGEPIdx(2)

proc setElemIndex(g: LLGen, typ: PType, x: llvm.ValueRef): llvm.ValueRef =
  if g.config.firstOrd(typ) != 0:
    # TODO Int128
    g.b.buildSub(
      x,
      constInt(x.typeOfX(), g.config.firstOrd(typ).toInt64().culonglong, llvm.False),
      g.nn("set.ord", x),
    )
  else:
    x

proc preCast(
    g: LLGen, unsigned: bool, ax: llvm.ValueRef, t: PType, lt: llvm.TypeRef = nil
): llvm.ValueRef =
  if ax == nil: # tyTyped works like this...
    return g.llType(t).constNull()

  let
    at = ax.typeOfX()
    atk = at.getTypeKind()
    lt =
      if lt != nil:
        lt
      else:
        g.llType(t)
    ltk = lt.getTypeKind()

  # A bool target (i1) is a truthiness test, not a width conversion:
  # truncating i8 -> i1 would map 2 to false, whereas C semantics
  # (and buildI1) map any nonzero value to true. This also covers
  # the float -> i1 case below, which fptoui would get wrong for
  # fractional values.
  if lt == g.int1Ty and isBoolType(t):
    if atk == IntegerTypeKind:
      return g.buildI1(ax)
    elif atk in llvm.HalfTypeKind .. llvm.PPC_FP128TypeKind:
      return
        g.b.buildFCmp(llvm.RealUNE, ax, ax.typeOfX().constNull(), g.nn("pre.bool", ax))

  if ltk == IntegerTypeKind and atk == IntegerTypeKind and
      at.getIntTypeWidth() != lt.getIntTypeWidth():
    return g.buildTruncOrExt(ax, lt, unsigned)

  if ltk in llvm.HalfTypeKind .. llvm.PPC_FP128TypeKind and
      atk in llvm.HalfTypeKind .. llvm.PPC_FP128TypeKind:
    if ltk > atk:
      return g.b.buildFPExt(ax, lt, g.nn("pre.fpe", ax))
    elif ltk < atk:
      return g.b.buildFPTrunc(ax, lt, g.nn("pre.fpt", ax))

  if ltk in llvm.HalfTypeKind .. llvm.PPC_FP128TypeKind and atk in [
    llvm.IntegerTypeKind
  ]:
    if unsigned:
      return g.b.buildSIToFP(ax, lt, g.nn("pre.sf", ax))
    else:
      return g.b.buildUIToFP(ax, lt, g.nn("pre.uf", ax))

  if ltk in [llvm.IntegerTypeKind] and atk in llvm.HalfTypeKind .. llvm.PPC_FP128TypeKind:
    if unsigned:
      return g.b.buildFPToUI(ax, lt, g.nn("pre.fu", ax))
    else:
      return g.b.buildFPToSI(ax, lt, g.nn("pre.fs", ax))

  ax

proc getUnreachableBlock(g: LLGen): llvm.BasicBlockRef =
  if g.f.unreachableBlock == nil:
    g.f.unreachableBlock = g.b.appendBasicBlockInContext(
      g.lc, g.nn("unreachable", g.b.getInsertBlock().getBasicBlockParent())
    )

    g.withBlock(g.f.unreachableBlock):
      discard g.b.buildUnreachable()

  g.f.unreachableBlock

proc getDeadBlock(g: LLGen): llvm.BasicBlockRef =
  # Sometimes, there might be dead code after a return statement or a noreturn
  # call such as an exception being raised. We use a block with no predecessors
  # to collect such code and let it be optimized away..

  g.f.deadBlocks.add(
    g.b.appendBasicBlockInContext(
      g.lc, g.nn("dead", g.b.getInsertBlock().getLastInstruction())
    )
  )

  g.f.deadBlocks[^1]

proc callCompilerProc(
    g: LLGen,
    name: string,
    args: openArray[llvm.ValueRef],
    noInvoke = false,
    noReturn = false,
): llvm.ValueRef =
  let sym = g.graph.getCompilerProc(name)
  if sym == nil:
    g.config.internalError("compiler proc not found: " & name)

  let f0 = g.genFunctionWithBody(sym).v
  let (f, fty) =
    if lfDynamicLib in sym.loc.flags:
      # dynlib proc: `f0` is a function-pointer global; load the bound pointer
      # and use the proc's real function type. Unlike `genCall`, the arguments
      # to `callCompilerProc` are emitted by internal call sites using the
      # declared (Nim) parameter types, so the call type must NOT apply the
      # C-ABI integer promotion widening - doing so desynchronises the
      # declared signature from the passed arguments (bad-signature assertion).
      (g.buildLoad2(g.ptrTy, f0, g.nn("dynlib.cp.load")), g.llProcType(sym.typ))
    else:
      (f0, f0.globalGetValueType())

  # bug #25919 follow-through: compiler procs whose result uses the sret
  # convention (string/seq on 64-bit targets, see `isInvalidReturnType`) take
  # the hidden result pointer as their first argument and return void - pass
  # a fresh zeroed slot for it and load the result back out of the slot.
  var resSlot: llvm.ValueRef = nil
  var allArgs: seq[llvm.ValueRef] = @[]
  if sym.typ[0] != nil and g.isInvalidReturnType(sym.typ[0]) and
      fty.getReturnType().getTypeKind() == llvm.VoidTypeKind:
    resSlot = g.localAlloca(sym.typ[0], "cp.res." & name, init = true)
    allArgs.add(resSlot)
  for a in args:
    allArgs.add(a)

  # Compiler-proc bool parameters are i1, but call sites may hold a
  # storage-form i8 (loaded from a location). Narrow only those
  # arguments that actually cross into a bool parameter.
  block:
    var idx = if resSlot != nil: 1 else: 0
    for param in sym.typ.procParams():
      let pt = param.sym.typ.skipTypes({tyVar, tyLent, tySink})
      if pt.kind in {tyOpenArray, tyVarargs}:
        idx += 2
      elif idx < allArgs.len:
        # pt is the underlying type; a var/lent bool parameter is passed
        # as a pointer, not a value, so only narrow value parameters.
        # isBoolValueType also unwraps distinct/alias bool parameters.
        if isBoolValueType(param.sym.typ):
          allArgs[idx] = g.toBoolVal(allArgs[idx], param.sym.typ)
        inc idx

  if noInvoke or g.f.nestedTryStmts.len == 0:
    let ret = g.buildCall2(fty, f, allArgs, name)
    if noReturn:
      discard g.b.buildUnreachable()
      g.b.positionBuilderAtEnd(g.getDeadBlock())
    if resSlot != nil and not noReturn:
      return g.buildLoad2(sym.typ[0], resSlot, g.nn("cp.res.load"))
    ret
  elif noReturn:
    let ret = g.buildCallOrInvokeBr(
      fty, f, g.getUnreachableBlock(), allArgs, g.nn("call.cp." & name)
    )
    g.b.positionBuilderAtEnd(g.getDeadBlock())
    ret
  else:
    let ret = g.buildCallOrInvoke(fty, f, allArgs, g.nn("call.cp." & name))
    if resSlot != nil:
      return g.buildLoad2(sym.typ[0], resSlot, g.nn("cp.res.load"))
    ret

proc callBSwap(g: LLGen, v: llvm.ValueRef, n: cuint): llvm.ValueRef =
  let
    it = llvm.intTypeInContext(g.lc, n)
    fty = llvm.functionType(it, [it])
    f = g.m.getOrInsertFunction("llvm.bswap.i" & $n, fty)

  g.buildCall2(fty, f, [v], g.nn("bswap", v))

proc callCTPop(g: LLGen, v: llvm.ValueRef, retTy: llvm.TypeRef): llvm.ValueRef =
  let
    it = v.typeOfX()
    fty = llvm.functionType(it, [it])
    f = g.m.getOrInsertFunction("llvm.ctpop.i" & $it.getIntTypeWidth(), fty)
    r = g.b.buildCall2(fty, f, [v], g.nn("ctpop", v))

  g.buildTruncOrExt(r, retTy, true)

proc callCTLZ(g: LLGen, v: llvm.ValueRef, retTy: llvm.TypeRef): llvm.ValueRef =
  let
    it = v.typeOfX()
    fty = llvm.functionType(it, [it, g.int1Ty])
    f = g.m.getOrInsertFunction("llvm.ctlz.i" & $it.getIntTypeWidth(), fty)
    r = g.b.buildCall2(fty, f, @[v, g.constInt1(false)], g.nn("ctlz", v))

  g.buildTruncOrExt(r, retTy, true)

proc callCTTZ(g: LLGen, v: llvm.ValueRef, retTy: llvm.TypeRef): llvm.ValueRef =
  let
    it = v.typeOfX()
    fty = llvm.functionType(it, [it, g.int1Ty])
    f = g.m.getOrInsertFunction("llvm.cttz.i" & $it.getIntTypeWidth(), fty)
    r = g.b.buildCall2(fty, f, @[v, g.constInt1(false)], g.nn("cttz", v))

  g.buildTruncOrExt(r, retTy, true)

# floor/ceil/trunc: llvm.<name>.<floatty> takes a float and returns the same type
proc callFloatIntrinsic(g: LLGen, name: string, v: llvm.ValueRef): llvm.ValueRef =
  let
    fty = v.typeOfX()
    fty2 = llvm.functionType(fty, [fty])
    suffix =
      case llvm.getTypeKind(fty)
      of llvm.FloatTypeKind: "f32"
      of llvm.DoubleTypeKind: "f64"
      of llvm.HalfTypeKind: "half"
      of llvm.FP128TypeKind: "fp128"
      else: ""
    f = g.m.getOrInsertFunction("llvm." & name & "." & suffix, fty2)

  g.b.buildCall2(fty2, f, [v], g.nn(name, v))

proc callRotateIntrinsic(
    g: LLGen, name: string, v: llvm.ValueRef, sh: llvm.ValueRef
): llvm.ValueRef =
  let
    it = v.typeOfX()
    shift = g.buildTruncOrExt(sh, it, true)
    fty = llvm.functionType(it, [it, it, it])
    f = g.m.getOrInsertFunction(name & ".i" & $it.getIntTypeWidth(), fty)

  g.b.buildCall2(fty, f, @[v, v, shift], g.nn(name, v))

proc callFFS(g: LLGen, v: llvm.ValueRef, retTy: llvm.TypeRef): llvm.ValueRef =
  let
    cttz = g.callCTTZ(v, retTy)
    plus = g.b.buildAdd(cttz, retTy.constInt(1, llvm.False), g.nn("ffs.add", v))
    isZero = g.b.buildICmp(llvm.IntEQ, v, v.typeOfX().constNull(), g.nn("ffs.zero", v))

  g.b.buildSelect(isZero, retTy.constNull(), plus, g.nn("ffs.sel", v))

proc callMemset(g: LLGen, tgt, v, len: llvm.ValueRef) =
  let v8 = g.buildTruncOrExt(v, g.int8Ty, true)
  if len.typeOfX().getIntTypeWidth() == 64:
    let
      fty = llvm.functionType(g.voidTy, [g.ptrTy, g.int8Ty, g.int64Ty, g.int1Ty])
      f = g.m.getOrInsertFunction("llvm.memset.p0.i64", fty)

    discard g.buildCall2(fty, f, [tgt, v8, len, g.constInt1(false)], "")
  else:
    let
      fty = llvm.functionType(g.voidTy, [g.ptrTy, g.int8Ty, g.int32Ty, g.int1Ty])
      f = g.m.getOrInsertFunction("llvm.memset.p0.i32", fty)
      len32 = g.b.buildZExt(len, g.int32Ty, "memset.l32")

    discard g.buildCall2(fty, f, [tgt, v8, len32, g.constInt1(false)], "")

proc callMemcpy(g: LLGen, tgt, src, len: llvm.ValueRef) =
  if len.typeOfX().getIntTypeWidth() == 64:
    let
      fty = llvm.functionType(g.voidTy, [g.ptrTy, g.ptrTy, g.int64Ty, g.int1Ty])
      f = g.m.getOrInsertFunction("llvm.memcpy.p0.p0.i64", fty)

    discard g.buildCall2(fty, f, [tgt, src, len, g.constInt1(false)], "")
  else:
    let
      fty = llvm.functionType(g.voidTy, [g.ptrTy, g.ptrTy, g.int32Ty, g.int1Ty])
      f = g.m.getOrInsertFunction("llvm.memcpy.p0.p0.i32", fty)
      len32 = g.b.buildZExt(len, g.int32Ty, "memcpy.l32")

    discard g.buildCall2(fty, f, [tgt, src, len32, g.constInt1(false)], "")

proc callCtpop(g: LLGen, v: llvm.ValueRef, size: BiggestInt): llvm.ValueRef =
  let
    bits = (size * 8).cuint
    fty = llvm.functionType(
      llvm.intTypeInContext(g.lc, bits), [llvm.intTypeInContext(g.lc, bits)]
    )
    f = g.m.getOrInsertFunction("llvm.ctpop.i" & $bits, fty)

  g.buildCall2(fty, f, [v], g.nn("ctpop", v))

proc callErrno(g: LLGen, prefix: string): llvm.ValueRef =
  # depending on the C library, errno will be a function - currently implemented
  # for glibc and windows

  let
    fty = llvm.functionType(g.ptrTy, [])
    f =
      if g.config.target.targetOS == osWindows:
        g.m.getOrInsertFunction("_errno", fty)
      else:
        g.m.getOrInsertFunction("__" & prefix & "errno_location", fty)

  g.buildCall2(fty, f, [], g.nn(prefix & "errno"))

proc callIobFunc(g: LLGen, idx: int32): llvm.ValueRef =
  # stdin/stdout/stderr for msvcrt/ucrt

  let
    fty = llvm.functionType(g.ptrTy, [g.int32Ty()])
    f = g.m.getOrInsertFunction("__acrt_iob_func", fty)
    tmp = g.localAlloca(g.ptrTy, g.nn("crt.tmp"))
    iob = g.buildCall2(fty, f, [g.constInt32(idx)], g.nn("__acrt_iob_func" & $idx))

  discard g.buildStore(iob, tmp)
  tmp

proc callEnviron(g: LLGen): llvm.ValueRef =
  # _environ for msvcrt/ucrt
  # TODO arm/msvcrt uses a different name here

  let
    fty = llvm.functionType(g.ptrTy, [])
    f = g.m.getOrInsertFunction("__p__environ", fty)
  g.buildCall2(fty, f, [], g.nn("_environ"))

proc callWithOverflow(
    g: LLGen, op: string, a, b: llvm.ValueRef, name: string
): llvm.ValueRef =
  let
    t = a.typeOfX()
    fty = llvm.functionType(llvm.structTypeInContext(g.lc, [t, g.int1Ty]), [t, t])
    f = g.m.getOrInsertFunction(
      "llvm." & op & ".with.overflow.i" & $t.getIntTypeWidth(), fty
    )

  g.buildCall2(fty, f, [a, b], name)

proc callRaise(
    g: LLGen, cond: llvm.ValueRef, raiser: string, args: varargs[llvm.ValueRef]
) =
  let
    raised = g.b.appendBasicBlockInContext(g.lc, g.nn("raise.call", cond))
    cont = g.b.appendBasicBlockInContext(g.lc, g.nn("raise.cont", cond))

  discard g.b.buildCondBr(cond, raised, cont)

  g.b.positionBuilderAtEnd(raised)
  discard g.callCompilerProc(raiser, args, noReturn = true)
  discard g.b.buildUnreachable()
  g.b.positionBuilderAtEnd(cont)

proc callBinOpWithOver(
    g: LLGen, a, b: llvm.ValueRef, op: Opcode, typ: PType
): llvm.ValueRef =
  # like tyChar, for example
  let u = g.isUnsigned(typ.skipTypes(abstractVar))

  proc doRangeCheck(v: llvm.ValueRef, typ: PType) =
    # TODO Int128
    let lt = g.b.buildICmp(
      llvm.IntSLT,
      v,
      constInt(v.typeOfX(), g.config.firstOrd(typ).toInt64.culonglong, llvm.False),
      g.nn("binop.over.rng.lt", a),
    )
    let gt = g.b.buildICmp(
      llvm.IntSGT,
      v,
      constInt(v.typeOfX(), g.config.lastOrd(typ).toInt64.culonglong, llvm.False),
      g.nn("binop.over.rng.gt", a),
    )

    let ltgt = g.b.buildOr(lt, gt, g.nn("binop.over.rng.or", a))
    g.callRaise(ltgt, "raiseOverflow")

  if op in [llvm.Add, llvm.Sub, llvm.Mul]:
    let opfn =
      case op
      of llvm.Add:
        if u: "uadd" else: "sadd"
      of llvm.Sub:
        if u: "usub" else: "ssub"
      of llvm.Mul:
        if u: "umul" else: "smul"
      else:
        g.config.internalError("bad overflow op")
        ""

    let
      bo = g.callWithOverflow(opfn, a, b, g.nn("binop.over." & $op, a))
      isover = g.b.buildExtractValue(bo, 1, g.nn("binop.isover", a))

    g.callRaise(isover, "raiseOverflow")

    result = g.b.buildExtractValue(bo, 0, g.nn("binop.v", a))

    let
      rangeTyp =
        typ.skipTypes({tyGenericInst, tyAlias, tySink, tyVar, tyLent, tyDistinct})
      rangeCheck = rangeTyp.kind in {tyRange, tyEnum}
    if rangeCheck:
      doRangeCheck(result, rangeTyp)
  else:
    let
      typ = typ.skipTypes(abstractVar)
      i64 = typ.kind == tyInt64
      ax =
        if i64:
          g.buildTruncOrExt(a, g.primitives[tyInt64], u)
        else:
          g.buildNimIntCast(a, u)
      bx =
        if i64:
          g.buildTruncOrExt(b, g.primitives[tyInt64], u)
        else:
          g.buildNimIntCast(b, u)

    if bx.isConstant() == llvm.False or constIntGetZExtValue(bx) == 0:
      let divzero =
        g.b.buildICmp(llvm.IntEQ, bx, ax.typeOfX().constNull(), "rc.divzero")

      g.callRaise(divzero, "raiseDivByZero")

    let bo =
      if op == llvm.SDiv:
        let
          opfn = if i64: "nimDivInt64" else: "nimDivInt"
          res = g.localAlloca(ax.typeOfX(), g.nn("res", a))
          isover = g.buildI1(g.callCompilerProc(opfn, [ax, bx, res]))

        g.callRaise(isover, "raiseOverflow")
        g.buildLoad2(res.getAllocatedType(), res)
      else:
        g.b.buildBinOp(op, ax, bx, "rc.bin")

    let rangeCheck =
      typ.kind in
      {tyRange, tyEnum, tyInt8, tyInt16, tyInt32, tyUInt8, tyUInt16, tyUint32}
    if rangeCheck:
      doRangeCheck(bo, typ)

    # Operands were normalised to int/int64 above; truncate back to
    # the result type (int8/int32/...), no-op when already that width.
    result = g.buildTruncOrExt(bo, g.llType(typ), typ)

proc callExpect(g: LLGen, v: llvm.ValueRef, expected: bool, typ: PType): llvm.ValueRef =
  # llvm.expect.i8 is a storage-level intrinsic: widen the i1 value, then
  # narrow the i8 result back
  let
    fty = llvm.functionType(g.int8Ty, [g.int8Ty, g.int8Ty])
    f = g.m.getOrInsertFunction("llvm.expect.i8", fty)
    res = g.b.buildCall2(
      fty,
      f,
      [g.toBoolStorage(v, typ), g.constInt8(int8(ord expected))],
      g.nn("expect", v),
    )

  g.toBoolVal(res, typ)

proc callEhTypeIdFor(g: LLGen, v: llvm.ValueRef): llvm.ValueRef =
  let
    fty = llvm.functionType(g.int32Ty, [g.ptrTy])
    f = g.m.getOrInsertFunction("llvm.eh.typeid.for.p0", fty)

  g.buildCall2(fty, f, [v], g.nn("eh.typeid", v))

proc callIsObj(g: LLGen, v: llvm.ValueRef, typ: PType): llvm.ValueRef =
  let
    # Type resides at the start of the object
    mtype = g.buildLoad2(g.ptrTy, v)

  if optTinyRtti in g.config.globalOptions:
    let
      cmpTo = g.constInt16(getObjDepth(typ))
      elem = g.constUInt32(genDisplayElem(MD5Digest(hashType(typ, g.config))))

    g.callCompilerProc("isObjDisplayCheck", [mtype, cmpTo, elem], noInvoke = true)
  else:
    let cmpTo = g.genTypeInfoV1(typ)
    g.callCompilerProc("isObj", [mtype, cmpTo], noInvoke = true)

proc callAsgnRef(g: LLGen, dest, src: llvm.ValueRef) =
  discard g.callCompilerProc("asgnRef", [dest, src], noInvoke = true)

proc callUnsureAsgnRef(g: LLGen, dest, src: llvm.ValueRef) =
  discard g.callCompilerProc("unsureAsgnRef", [dest, src], noInvoke = true)

# These are taken from cgen and take care of some of the fallout from the
# beautiful copy-on-write string literal pessimisation :/
proc cowBracket(g: LLGen, n: PNode) =
  if n.kind == nkBracketExpr and optSeqDestructors in g.config.globalOptions:
    let strCandidate = n[0]
    if strCandidate.typ.skipTypes(abstractInst).kind == tyString:
      let ax = g.genNode(strCandidate, false).v
      discard g.callCompilerProc("nimPrepareStrMutationV2", [ax])

proc cow(g: LLGen, n: PNode) =
  if n.kind == nkHiddenAddr:
    cowBracket(g, n[0])

proc typeSuffix(t: llvm.TypeRef): string =
  case t.getTypeKind
  of HalfTypeKind:
    "f16"
  of FloatTypeKind:
    "f32"
  of DoubleTypeKind:
    "f64"
  of X86FP80TypeKind:
    "f80"
  of FP128TypeKind:
    "f128"
  of PPC_FP128TypeKind:
    "ppcf128"
  of IntegerTypeKind:
    "i" & $llvm.getIntTypeWidth(t)
  else:
    raiseAssert "unexpected type suffix " & $t

proc callFabs(g: LLGen, v: llvm.ValueRef): llvm.ValueRef =
  let
    t = v.typeOfX()
    fty = llvm.functionType(t, [t])
    f = g.m.getOrInsertFunction("llvm.fabs." & typeSuffix(t), fty)

  g.buildCall2(fty, f, [v], g.nn("fabs", v))

proc callCopysign(g: LLGen, a, b: llvm.ValueRef): llvm.ValueRef =
  let
    t = a.typeOfX()
    fty = llvm.functionType(t, [t])
    f = g.m.getOrInsertFunction("llvm.copysign." & typeSuffix(t), fty)

  g.buildCall2(fty, f, [a, b], g.nn("copysign", a))

proc genObjectInitFields(
    g: LLGen, mapper: var FieldMapper, n: PNode, ty: llvm.TypeRef, v: llvm.ValueRef
) =
  if n == nil:
    return
  case n.kind
  of nkRecList:
    for child in n:
      g.genObjectInitFields(mapper, child, ty, v)
  of nkRecCase:
    withRecCase(n, ty, v):
      g.genObjectInitFields(recMapper, branch.lastSon, branchTy, storeGEP)
  of nkSym:
    let field = n.sym
    if field.typ.isEmptyType():
      return

    let element = g.addField(mapper, g.llStorageType(field.typ), field)
    if analyseObjectWithTypeField(field.typ) != frNone:
      let gep = g.b.buildStructGEP2(ty, v, cuint element, g.nn("oi", field))
      g.genObjectInit(field.typ, gep)
  else:
    g.config.internalError(n.info, "Unexpected kind in genObjectInitFields: " & $n.kind)

proc genObjectInit(g: LLGen, typ: PType, v: llvm.ValueRef, setType: bool) =
  ## Set the mtype field of the object to its static type - ie when traversing
  ## a type hierarchy of an object, we set it for the most derived type only -
  ## then we repeat the process for object and array fields
  let
    xtyp = typ.skipTypes(irrelevantForBackend)
    ty = g.llType(typ)

  case xtyp.kind
  of tyArray:
    let elemTyp = xtyp.elemType.skipTypes(irrelevantForBackend)
    if analyseObjectWithTypeField(elemTyp) != frNone:
      let arraySize = g.constNimInt(lengthOrd(g.config, xtyp[0]))
      g.withLoop(arraySize, "oi.arr"):
        let gep = g.b.buildInboundsGEP2(ty, v, [g.gep0, i], g.nn("oi.arr.gep", v))
        g.genObjectInit(xtyp.elemType, gep)
  of tyObject:
    if setType and not isObjLackingTypeField(xtyp):
      let ti = g.genTypeInfo(typ)
      # `mtype` field always at beginning of object
      discard g.buildStore(ti, v)

    var mapper = FieldMapper(packed: tfPacked in xtyp.flags)
    if xtyp[0] != nil:
      let supTyp = xtyp[0].skipTypes(skipPtrs)
      discard g.addField(mapper, g.llStorageType(supTyp), supTyp)
      g.genObjectInit(supTyp, v, false)
    elif xtyp.hasMTypeField(): # Skip m_type in inheritable root object
      discard g.addField(mapper, g.ptrTy, int(g.ptrBits div 8), int(g.ptrBits div 8))

    if analyseObjectWithTypeField(xtyp) == frEmbedded:
      g.genObjectInitFields(mapper, xtyp.n, ty, v)

    if isException(xtyp):
      let
        tgt = g.b.buildInboundsGEP2(ty, v, g.excNameIndex(typ), g.nn("name", v))
        ename = typ.skipTypes(abstractInst).sym.name.s
        pname = g.constCStringPtr(ename)

      discard g.buildStore(pname, tgt)
  of tyTuple:
    var mapper = FieldMapper(packed: tfPacked in typ.flags)
    for i, tf in xtyp.ikids:
      if tf.isEmptyType():
        continue

      let element = g.addField(mapper, g.llStorageType(tf), tf)
      if analyseObjectWithTypeField(tf) != frNone:
        let gep = g.b.buildStructGEP2(ty, v, cuint element, g.nn("oi.field" & $i, v))
        g.genObjectInit(tf, gep)
  else:
    discard

proc externGlobal(g: LLGen, s: PSym): LLValue =
  # Extra symbols that the compiler fetches from header files - we'll need
  # a better solution than hard-coding them, at some point
  # These are typically "nodecl", "importc" and/or "header" tagged in
  # the std library
  let
    name = g.llName(s)
    t = g.llStorageType(s.typ)
  case name
  of "errno":
    LLValue(v: g.callErrno(""))
  of "h_errno":
    LLValue(v: g.callErrno("h_"))
  else:
    if g.config.target.targetOS == osWindows:
      if name == "stdin":
        return LLValue(v: g.callIobFunc(0))
      if name == "stdout":
        return LLValue(v: g.callIobFunc(1))
      if name == "stderr":
        return LLValue(v: g.callIobFunc(2))
      if name == "_environ":
        return LLValue(v: g.callEnviron())

    if s.id in g.symbols and not g.interactive():
      g.symbols[s.id]
    elif (let v = g.m.getNamedGlobal(name); v != nil):
      let tmp = LLValue(v: v, storage: s.loc.storage)
      g.symbols[s.id] = tmp
      tmp
    else:
      let tmp = LLValue(v: g.m.addGlobal(t, name))
      g.symbols[s.id] = tmp
      tmp

proc genLocal(g: LLGen, n: PNode): LLValue =
  let s = n.sym
  if s.loc.k == locNone:
    fillLocOf(s, locLocalVar, n, OnStack)
    if s.kind == skLet:
      incl(s.locImpl.flags, lfNoDeepCopy)

  let lv = LLValue(v: g.localAlloca(s), lode: n, storage: s.loc.storage)
  g.symbols[s.id] = lv
  if g.d != nil and s.kind in {skVar, skLet, skForVar}:
    g.debugVariable(s, lv.v)
  lv

proc genGlobal(g: LLGen, n: PNode, isConst: bool): LLValue =
  let
    sym = n.sym
    typ = sym.typ.skipTypes(abstractInst)
    ty = g.llStorageType(typ)
    name = g.llName(sym)

  if sym.id in g.symbols:
    return g.refGlobal(g.symbols[sym.id], name, ty)

  if sym.loc.k == locNone:
    fillLocOf(sym, locGlobalVar, n, if isConst: OnStatic else: OnHeap)

  # Couldn't find by id - should we get by name also? this seems to happen for
  # stderr for example which turns up with two different id:s.. what a shame!
  if (let v = g.m.getNamedGlobal(name); v != nil):
    let tmp = LLValue(v: v, lode: n, storage: sym.loc.storage)
    g.symbols[sym.id] = tmp
    return tmp

  let
    v = g.m.addGlobal(ty, name)
    isBpfMap =
      g.config.isBpfTarget() and sfExportc in sym.flags and name.startsWith("bpf_map_")

  if sfImportc in sym.flags or lfExportLib in sym.loc.flags:
    v.setLinkage(llvm.ExternalLinkage)
  elif {sfExportc, sfCompilerProc} * sym.flags == {sfExportc}:
    v.setVisibility(llvm.HiddenVisibility)
    v.setLinkage(g.tgtExportLinkage)
    v.setInitializer(ty.constNull())
  else:
    v.setLinkage(g.defaultGlobalLinkage())
    v.setInitializer(ty.constNull())

  if isBpfMap:
    # BPF map definitions are materialized in `.maps`. Keep them externally
    # visible so the optimizer cannot discard an otherwise unreferenced map.
    v.setLinkage(llvm.ExternalLinkage)
    v.setSection(".maps")

  if sfThread in sym.flags and optThreads in g.config.globalOptions:
    v.setThreadLocal(llvm.True)
  g.debugGlobal(sym, v)

  if isConst:
    # Map definitions are loader metadata. Keep a BPF map section writable even
    # when the source uses a global `let`; LLVM otherwise emits it read-only.
    v.setGlobalConstant(isBpfMap.toBool())

  if sym.kind in {skLet, skVar, skField, skForVar} and sym.alignment > 0:
    # Honor explicit alignment on the symbol
    v.setAlignment(cuint sym.alignment)
  else:
    # Only set alignment if it exceeds the default llvm alignment for the
    # type - this lets llvm choose an appropriate alignment according to
    # target preferences (for globals, this might be greater than the default)
    let na = g.config.getAlign(typ).int
    if na != szUnknownSize:
      let
        dl = g.m.getModuleDataLayout()
        da = dl.aBIAlignmentOfType(ty).int
      if na > da:
        v.setAlignment(cuint na)

  result = LLValue(v: v, lode: n, storage: sym.loc.storage)
  g.symbols[sym.id] = result

proc supportsMemset(typ: PType): bool =
  supportsCopyMem(typ) and analyseObjectWithTypeField(typ) == frNone

proc initLocalVar(
    g: LLGen, s: PSym, t: PType, v: llvm.ValueRef, immediateAssign: bool
) =
  if sfNoInit notin s.flags:
    # When the type does not support copyMem assignment will be done with
    # the assumption that the "inital" value is 0 (for example via asgnRef)
    # This is a conservative estimate - in some cases it leads to dead zero
    # stores (TODO: figure it out)
    if not immediateAssign or not supportsMemset(t):
      g.withNoDebugLoc:
        g.buildStoreNull(g.llStorageType(t), v)
        g.genObjectInit(t, v)

proc isAssignedImmediately(g: LLGen, n: PNode): bool {.inline.} =
  if n.kind == nkEmpty:
    false
  # TODO RVO and return-by-pointer
  else:
    true

template withRangeItems(il: untyped, typ: PType, n: PNode, body: untyped) =
  let
    ax = g.genNode(s[0], true).v
    bx = g.genNode(s[1], true).v
    b = g.setElemIndex(typ, bx)

  # loop! init idx
  let i = g.localAlloca(ax.typeOfX(), g.nn("rng.i", n))
  discard g.buildStore(ax, i)

  let
    rcmp = g.b.appendBasicBlockInContext(g.lc, g.nn("rng.cmp", n))
    rloop = g.b.appendBasicBlockInContext(g.lc, g.nn("rng.loop", n))
    rdone = g.b.appendBasicBlockInContext(g.lc, g.nn("rng.done", n))

  # jump to comparison
  discard g.b.buildBr(rcmp)

  # check idx
  g.b.positionBuilderAtEnd(rcmp)
  let il = g.buildLoad2(i.getAllocatedType(), i)
  let cond = g.b.buildICmp(llvm.IntSLE, il, b, g.nn("rng.sle", n))
  discard g.b.buildCondBr(cond, rloop, rdone)

  # loop body
  g.b.positionBuilderAtEnd(rloop)

  body

  # inc idx
  let next = g.b.buildAdd(il, constInt(il.typeOfX(), 1, llvm.False), g.nn("rng.inc", n))
  discard g.buildStore(next, i)
  # back to comparison
  discard g.b.buildBr(rcmp)

  # continue at the end
  g.b.positionAndMoveToEnd(rdone)

proc genFakeImpl(g: LLGen, s: PSym, f: llvm.ValueRef): bool =
  # sometimes the implementation in the nim std library doesn't work for llvm
  # but really needs to be there.. candidate for upstreaming...
  case s.originatingModule.name.s
  of "system":
    case s.name.s
    of "rawProc":
      g.withBlock(appendBasicBlockInContext(g.lc, f, g.nn("entry.fake", s))):
        let
          gep = g.buildClosurePrcGEP(f.getParam(0))
          p = g.buildLoad2(g.ptrTy, gep)
        discard g.b.buildRet(p)
      return true
    of "rawEnv":
      g.withBlock(appendBasicBlockInContext(g.lc, f, g.nn("entry.fake", s))):
        let
          gep = g.buildClosureEnvGEP(f.getParam(0))
          p = g.buildLoad2(g.ptrTy, gep)
        discard g.b.buildRet(p)
      return true
    of "finished":
      # TODO clean this up now that mFinished is a magic
      g.withBlock(appendBasicBlockInContext(g.lc, f, g.nn("entry.fake", s))):
        let
          gep = g.buildClosureEnvGEP(f.getParam(0))
          env = g.buildLoad2(g.ptrTy, gep)
          stateGep = g.b.buildInboundsGEP2(g.intTy, env, [g.gep1], g.nn("state", env))
          state = g.buildLoad2(g.intTy, stateGep)
          cmp = g.b.buildICmp(llvm.IntSLT, state, g.ni0, g.nn("finished.cmp", s))
        discard g.b.buildRet(cmp)
      return true
    of "addInt", "subInt", "mulInt", "addInt64", "subInt64", "mulInt64":
      # prefer intrinsic for these...
      g.withBlock(appendBasicBlockInContext(g.lc, f, g.nn("entry.fake", s))):
        let
          a = f.getParam(0)
          b = f.getParam(1)
          res =
            case s.name.s
            of "addInt", "addInt64":
              g.callBinOpWithOver(a, b, llvm.Add, s.typ.elementType)
            of "subInt", "subInt64":
              g.callBinOpWithOver(a, b, llvm.Sub, s.typ.elementType)
            of "mulInt", "mulInt64":
              g.callBinOpWithOver(a, b, llvm.Mul, s.typ.elementType)
            else:
              g.config.internalError("checked above!")
              nil
        discard g.b.buildRet(res)
      return true

proc callReset(g: LLGen, typ: PType, v: LLValue)

proc genResetFields(
    g: LLGen, mapper: var FieldMapper, n: PNode, ty: llvm.TypeRef, v: LLValue
) =
  if n == nil:
    return
  case n.kind
  of nkRecList:
    for child in n:
      g.genResetFields(mapper, child, ty, v)
  of nkRecCase:
    withRecCase(n, ty, v.v):
      g.genResetFields(recMapper, branch.lastSon, branchTy, LLValue(v: storeGEP))

    g.buildStoreNull(tagTy, tagGEP)
  of nkSym:
    let field = n.sym
    if field.typ.isEmptyType():
      return

    g.debugUpdateLoc(field)

    let
      element = g.addField(mapper, g.llStorageType(field.typ), field)
      gep = g.b.buildStructGEP2(ty, v, cuint element, g.nn("reset", field))
    g.callReset(field.typ, gep)
  else:
    g.config.internalError("Unexpected kind in genResetFields: " & $n.kind)

proc genReset(g: LLGen, typ: PType, v: LLValue) =
  let
    typ = typ.skipTypes(abstractInst)
    ty = g.llType(typ)

  if supportsMemset(typ):
    g.buildStoreNull(g.llStorageType(typ), v.v)
  else:
    case typ.kind
    of tyArray:
      let
        et = typ.elemType
        arraySize = g.constNimInt(lengthOrd(g.config, typ[0]))
      g.withLoop(arraySize, "reset.arr"):
        let gep = g.b.buildInboundsGEP2(ty, v.v, [g.gep0, i], g.nn("reset.gep", v))
        g.callReset(et, LLValue(v: gep))
    of tyObject:
      var mapper = FieldMapper(packed: tfPacked in typ.flags)

      if typ[0] != nil:
        let supTyp = typ[0].skipTypes(skipPtrs)
        discard g.addField(mapper, g.llStorageType(supTyp), supTyp)
        g.callReset(supTyp, v)
      elif typ.hasMTypeField(): # Skip m_type in inheritable root object
        discard g.addField(mapper, g.ptrTy, int(g.ptrBits div 8), int(g.ptrBits div 8))

      g.genResetFields(mapper, typ.n, ty, v)
    of tyTuple:
      var mapper = FieldMapper(packed: tfPacked in typ.flags)
      for i, tf in typ.ikids:
        if tf.isEmptyType():
          continue
        let
          element = g.addField(mapper, g.llStorageType(tf), tf)
          gep = g.b.buildStructGEP2(ty, v, cuint element, g.nn("reset.field" & $i, v))
        g.callReset(tf, gep)
    of tyString, tyRef, tySequence:
      g.genRefAssign(v, ty.constNull())
    of tyProc:
      if typ.callConv == ccClosure:
        let p = g.buildClosurePrcGEP(v.v)
        g.buildStoreNull(g.ptrTy, p)

        let e = g.buildClosureEnvGEP(v.v)
        g.genRefAssign(LLValue(v: e), g.nullPtr)
      else:
        g.buildStoreNull(ty, v.v)
    else:
      g.config.internalError("Unexpected kind in genReset: " & $typ.kind)

proc genResetFunc(g: LLGen, typ: PType): llvm.ValueRef =
  let
    typ = skipTypes(typ, abstractInst)
    sig = hashType(typ, g.config)
    name = ".reset." & g.llname(typ, sig)
    ft = llvm.functionType(g.voidTy, [g.ptrTy], false) # g.llTyp(typ).pointerType

  g.resets.withValue(sig, reset):
    return g.refFunction(reset[], name, ft)

  let f = g.addNimFunction(name, ft)
  g.resets[sig] = f

  f.getParam(0).setValueName("v")

  f.setLinkage(g.defaultFunctionLinkage())

  let llf = g.newLLFunc(f, nil)

  if g.d != nil:
    let dt = g.debugType(typ)

    llf.ds = g.debugFunction(nil, [nil, dt], f)

  g.withFunc(llf):
    g.debugUpdateLoc(typ.sym)

    g.withBlock(g.section(g.f, secBody)):
      g.genReset(typ, LLValue(v: f.getParam(0)))
      g.f.sections[secLastBody] = g.b.getInsertBlock()

    g.withBlock(g.section(g.f, secReturn)):
      discard g.b.buildRetVoid()

    g.finalize()

  return f

proc callReset(g: LLGen, typ: PType, v: LLValue) =
  ## Take a valid object and reset it to the default-initialized state - in
  ## particular, `mtype` must be set prior to calling this function and it is
  ## assumed that all data is in a valid pre-state (ie pointers are null or
  ## dereferencable)
  let
    typ = skipTypes(typ, abstractInst)
    ty = g.llType(typ)

  if optSeqDestructors in g.config.globalOptions or supportsMemset(typ): # Fast path
    g.buildStoreNull(g.llStorageType(typ), v.v)
    # the zero-store wipes the object's type header (and any embedded object
    # type headers); restore them so the value is a valid default again
    g.genObjectInit(typ, v.v)
  elif typ.kind in {tyString, tyRef, tySequence}:
    g.genRefAssign(v, ty.constNull())
  else:
    let
      f = g.genResetFunc(typ)
      fty = f.globalGetValueType()
    discard g.buildCall2(fty, f, [v.v], "")

proc callAssign(
  g: LLGen, typ: PType, dest, src, shallow: llvm.ValueRef, checkType = true
)

proc genAssignFields(
    g: LLGen,
    mapper: var FieldMapper,
    n: PNode,
    ty: llvm.TypeRef,
    dest, src, shallow: llvm.ValueRef,
) =
  if n == nil:
    return
  case n.kind
  of nkRecList:
    for child in n:
      g.genAssignFields(mapper, child, ty, dest, src, shallow)
  of nkRecCase:
    block: # Reset kind-specific fields of the destination
      # TODO: we could skip this if tag is unchanged
      var mapper = mapper
      withRecCase(n, ty, dest):
        g.genResetFields(recMapper, branch.lastSon, branchTy, LLValue(v: storeGEP))

    block: # Set field discriminator and copy fields
      withRecCase(n, ty, src):
        let destTagGEP =
          g.b.buildStructGEP2(ty, dest, cuint tagElement, g.nn("asgn.tagd", dest))
        discard g.buildStore(tag, destTagGEP)

        let destGEP = g.b.buildStructGEP2(
          ty, dest, cuint storeElement, g.nn("vari.dest.branch", dest)
        )

        g.genAssignFields(
          recMapper, branch.lastSon, branchTy, destGEP, storeGEP, shallow
        )
  of nkSym:
    let field = n.sym
    if field.typ.isEmptyType():
      return

    g.debugUpdateLoc(field)

    let
      element = g.addField(mapper, g.llStorageType(field.typ), field)
      gepd = g.b.buildStructGEP2(ty, dest, cuint element, g.nn("asgn.d", field))
      geps = g.b.buildStructGEP2(ty, src, cuint element, g.nn("asgn.s", field))
    g.callAssign(field.typ, gepd, geps, shallow)
  else:
    g.config.internalError("Unexpected kind in genResetFields: " & $n.kind)

proc loadNimSeqShallow(g: LLGen, srcl, shallow: llvm.ValueRef): llvm.ValueRef =
  # Return true iff srcl is nil or shallow
  const seqShallowFlag = int.low

  let
    pre = g.b.getInsertBlock()
    lnotnil = g.b.appendBasicBlockInContext(g.lc, g.nn("lnss.notnil", srcl))
    ldone = g.b.appendBasicBlockInContext(g.lc, g.nn("lnss.done", srcl))
    cond = g.b.buildICmp(
      llvm.IntEQ, srcl, srcl.typeOfX().constNull(), g.nn("lnss.isnil", srcl)
    )

  discard g.b.buildCondBr(cond, ldone, lnotnil)

  g.b.positionBuilderAtEnd(lnotnil)

  let
    lnotshallow = g.b.appendBasicBlockInContext(g.lc, g.nn("lnss.notshallow", srcl))
    isShallow = g.b.buildICmp(
      llvm.IntUGT,
      shallow,
      shallow.typeOfX().constNull(),
      g.nn("lnss.isshallow", shallow),
    )
  discard g.b.buildCondBr(isShallow, ldone, lnotshallow)

  g.b.positionBuilderAtEnd(lnotshallow)
  let
    cap = g.buildNimSeqCapGEP(srcl)
    capl = g.buildLoad2(g.intTy, cap)
    shallowCap =
      g.b.buildAnd(capl, g.constNimInt(seqShallowFlag), g.nn("lnss.flag", capl))
    shallowCapBool = g.b.buildICmp(
      llvm.IntEQ,
      shallowCap,
      g.constNimInt(seqShallowFlag),
      g.nn("lnss.cond", shallowCap),
    )

  discard g.b.buildBr(ldone)

  g.b.positionBuilderAtEnd(ldone)

  # body or default
  let phi = g.b.buildPHI(g.int1Ty, g.nn("lnss.phi", srcl))
  phi.addIncoming([cond, isShallow, shallowCapBool], [pre, lnotnil, lnotshallow])

  phi

proc genAssign(g: LLGen, typ: PType, dest, src, shallow: llvm.ValueRef) =
  assert optSeqDestructors notin g.config.globalOptions
  # non-generic version of `assign.genericAssign`
  let
    typ = typ.skipTypes(abstractInst)
    ty = g.llType(typ)

  if supportsCopyMem(typ):
    let size = g.constStoreSize(g.llType(typ))
    g.callMemcpy(dest, src, size)
  else:
    case typ.kind
    of tyArray:
      let
        et = typ.elemType
        arraySize = g.constNimInt(lengthOrd(g.config, typ[0]))
      g.withLoop(arraySize, "asgn.arr"):
        let
          gepd = g.b.buildInboundsGEP2(ty, dest, [g.gep0, i], g.nn("asgn.d", dest))
          geps = g.b.buildInboundsGEP2(ty, src, [g.gep0, i], g.nn("asgn.s", src))
        g.callAssign(et, gepd, geps, shallow, false)
    of tyObject:
      var mapper = FieldMapper(packed: tfPacked in typ.flags)

      if typ[0] != nil: # Skip super type field
        let supTyp = typ[0].skipTypes(skipPtrs)
        discard g.addField(mapper, g.llStorageType(supTyp), supTyp)
        g.callAssign(supTyp, dest, src, shallow, false)
      elif typ.hasMTypeField: # Skip m_type in inheritable root object
        discard g.addField(mapper, g.ptrTy, int(g.ptrBits div 8), int(g.ptrBits div 8))

      g.genAssignFields(mapper, typ.n, ty, dest, src, shallow)
    of tyTuple:
      var mapper = FieldMapper(packed: tfPacked in typ.flags)
      for i, tf in typ.ikids:
        if tf.isEmptyType():
          continue
        let
          element = g.addField(mapper, g.llStorageType(tf), tf)
          gepd =
            g.b.buildStructGEP2(ty, dest, cuint element, g.nn("asgn.field" & $i, dest))
          geps =
            g.b.buildStructGEP2(ty, src, cuint element, g.nn("asgn.field" & $i, src))
        g.callAssign(tf, gepd, geps, shallow)
    of tyString:
      let srcl = g.buildLoad2(ty, src)

      if optSeqDestructors in g.config.globalOptions:
        discard g.buildStore(srcl, dest)
      else:
        let
          srcl = g.buildLoad2(g.ptrTy, src)
          pre = g.b.getInsertBlock()
          lcopy = g.b.appendBasicBlockInContext(g.lc, g.nn("asgn.copy", srcl))
          lasgn = g.b.appendBasicBlockInContext(g.lc, g.nn("asgn.asgn", srcl))

        discard g.b.buildCondBr(shallow, lasgn, lcopy)

        g.b.positionBuilderAtEnd(lcopy)

        let
          # copyString checks nil and flags in string
          v = g.callCompilerProc("copyString", [srcl])
        discard g.b.buildBr(lasgn)

        g.b.positionBuilderAtEnd(lasgn)

        # body or default
        let phi = g.b.buildPHI(v.typeOfX(), g.nn("nilcheck.phi", v))
        phi.addIncoming([srcl, v], [pre, lcopy])

        g.callUnsureAsgnRef(dest, phi)
    of tyRef:
      let srcl = g.buildLoad2(g.ptrTy, src)
      g.callUnsureAsgnRef(dest, srcl)
    of tySequence:
      let
        srcl = g.buildLoad2(g.ptrTy, src)
        shallowCond = g.loadNimSeqShallow(srcl, shallow)
        pre = g.b.getInsertBlock()
        lcopy = g.b.appendBasicBlockInContext(g.lc, g.nn("asgn.copy", srcl))
        lasgn = g.b.appendBasicBlockInContext(g.lc, g.nn("asgn.asgn", srcl))

      discard g.b.buildCondBr(shallowCond, lasgn, lcopy)

      g.b.positionBuilderAtEnd(lcopy)
      let
        elemTyp = typ.elemType()
        seqTy = g.llSeqPayloadType(typ)
        seqlen = g.loadNimSeqLen(srcl)

        srcphi = g.withNotNilOrNull(seqlen, g.ptrTy):
          if supportsCopyMem(elemTyp):
            let srcc =
              g.callCompilerProc("nimNewSeqOfCap", [g.genTypeInfoV1(typ), seqlen])
            discard g.buildStore(seqlen, srcc)

            let
              srcp = g.buildNimSeqDataGEP(seqTy, srcl)
              destp = g.buildNimSeqDataGEP(seqTy, srcc)
              dl = g.m.getModuleDataLayout()
              elemSize = g.constNimInt(int dl.storeSizeOfType(g.llType(elemTyp)))
              byteLen = g.b.buildMul(seqlen, elemSize, g.nn("asgn.bytes", src))
            g.callMemcpy(destp, srcp, byteLen)
            srcc
          else:
            let srcc = g.callCompilerProc("newSeq", [g.genTypeInfoV1(typ), seqlen])
            if elemTyp.kind != tyEmpty:
              g.withLoop(seqlen, "asgn.seq"):
                let
                  geps = g.buildNimSeqDataGEP(seqTy, srcl, i)
                  gepd = g.buildNimSeqDataGEP(seqTy, srcc, i)
                g.callAssign(elemTyp, gepd, geps, shallow, false)
            srcc
        postasgn = g.b.getInsertBlock()
      discard g.b.buildBr(lasgn)

      g.b.positionBuilderAtEnd(lasgn)
      let phi = g.b.buildPhi(g.ptrTy, g.nn("asgn.phi", srcl))
      phi.addIncoming([srcl, srcphi], [pre, postasgn])
      g.callUnsureAsgnRef(dest, phi)
    of tyProc:
      if typ.callConv == ccClosure:
        block:
          let
            srcp = g.buildClosurePrcGEP(src)
            srcl = g.buildLoad2(g.ptrTy, srcp)
            destp = g.buildClosurePrcGEP(dest)

          discard g.buildStore(srcl, destp)
        block:
          let
            srce = g.buildClosureEnvGEP(src)
            srcl = g.buildLoad2(g.ptrTy, srce)
            destp = g.buildClosureEnvGEP(dest)
          g.callUnsureAsgnRef(destp, srcl)
      else:
        let srcl = g.buildLoad2(g.ptrTy, src)
        discard g.buildStore(srcl, dest)
    else:
      g.config.internalError("Unexpected kind in genAssign: " & $typ.kind)

proc genAssignFunc(g: LLGen, typ: PType): llvm.ValueRef =
  ## Generate an assignment function for non-trivial types - takes the form:
  ## define internal void @.asgn.Xxx(ptr %dest, ptr %src, i8 %shallow) where
  ## the arguments are the same as for `assign.genericAssign`
  let
    typ = skipTypes(typ, abstractInst)
    sig = hashType(typ, g.config)
  g.assigns.withValue(sig, asgn):
    return asgn[]

  let
    name = ".asgn." & g.llname(typ, sig)
    ft = llvm.functionType(g.voidTy, [g.ptrTy, g.ptrTy, g.int1Ty], false)
      # g.llTyp(typ).pointerType

  let f = g.addNimFunction(name, ft)
  g.assigns[sig] = f

  f.getParam(0).setValueName("dest")
  f.getParam(1).setValueName("src")
  f.getParam(2).setValueName("shallow")

  f.setLinkage(g.defaultFunctionLinkage())

  let llf = g.newLLFunc(f, nil)

  if g.d != nil:
    let
      dt = g.d.dIBuilderCreatePointerType(g.debugType(typ), g.ptrBits, g.ptrBits, "")
      db = g.dtypes[tyBool] # TODO do we need a `bit` debug type?

    llf.ds = g.debugFunction(nil, [nil, dt, dt, db], f)

  g.withFunc(llf):
    g.debugUpdateLoc(typ.sym)

    g.withBlock(g.section(g.f, secBody)):
      g.genAssign(typ, f.getParam(0), f.getParam(1), f.getParam(2))
      g.f.sections[secLastBody] = g.b.getInsertBlock()

    g.withBlock(g.section(g.f, secReturn)):
      discard g.b.buildRetVoid()

    g.finalize()

  return f

proc callAssign(
    g: LLGen, typ: PType, dest, src, shallow: llvm.ValueRef, checkType = true
) =
  let typ = skipTypes(typ, abstractInst)

  if checkType and typ.kind == tyObject and not isObjLackingTypeField(typ):
    let mtype = g.buildLoad2(g.ptrTy, src)
    g.withNotNil(mtype):
      discard g.callCompilerProc("chckObjAsgn", [mtype, g.genTypeInfoV1(typ)])

  if supportsCopyMem(typ): # Fast path
    let size = g.constStoreSize(g.llType(typ))
    g.callMemcpy(dest, src, size)
  elif typ.kind == tyRef:
    let srcl = g.buildLoad2(g.ptrTy, src)
    g.callUnsureAsgnRef(dest, srcl)
  else:
    let
      f = g.genAssignFunc(typ)
      fty = f.globalGetValueType()
    discard g.buildCall2(fty, f, [dest, src, shallow], "")

# TODO using a constant here results in compile-time differences in hash member
#      order which is weird
let noUnwinds = toHashSet(
  [
    ("ansi_c", "c_memchr"),
    ("ansi_c", "c_memcmp"),
    ("ansi_c", "c_memcpy"),
    ("ansi_c", "c_memmove"),
    ("ansi_c", "c_memset"),
    ("ansi_c", "c_strcmp"),
    ("ansi_c", "c_strlen"),
    ("ansi_c", "c_strstr"),
    ("ansi_c", "c_abort"),
    ("ansi_c", "c_malloc"),
    ("ansi_c", "c_calloc"),
    ("ansi_c", "c_free"),
    ("ansi_c", "c_realloc"),
    ("nlvm_system", "mmap"),
    ("nlvm_system", "munmap"),
    ("system", "mmap"),
    ("system", "munmap"),
    ("system", "rawQuit"),
  ]
)

proc addNimFunction(g: LLGen, sym: PSym): llvm.ValueRef =
  ## Add a function prototype for a nim function to the given module
  let
    name = g.llName(sym)
    typ = sym.typ.skipTypes(abstractInst)
    cRet = g.usesCStructReturn(sym, typ)
    ty = g.llProcType(
      typ, typ.callConv == ccClosure, sret = not cRet, foreign = isForeignProc(sym)
    )
    f = g.addNimFunction(name, ty)

  if sfNoReturn in sym.flags:
    f.addFuncAttribute(g.attrNoReturn)

  if typ.callConv == ccNoInline:
    f.addFuncAttribute(g.attrNoInline)

  # This attribute hopefully works around
  # https://github.com/nim-lang/Nim/issues/10625
  # It's also good for profiling - https://fedoraproject.org/wiki/Changes/fno-omit-frame-pointer
  # has lots of links on this topic.
  f.addFuncAttribute(g.attrFPAll)

  # LLVM 23 dropped `Os`/`Oz` from the PassBuilder pipeline strings;
  # size optimization is now `default<O2>` + this per-function attribute.
  # Honor both the per-symbol option and the global `--opt:size`.
  if optOptimizeSize in sym.options or optOptimizeSize in g.config.options:
    f.addFuncAttribute(g.attrOptsize)

  if sym.name.s in [
    "sysFatal", "raiseOverflow", "raiseDivByZero", "raiseFloatInvalidOp",
    "raiseFloatOverflow", "raiseAssert", "raiseRangeErrorNoArgs", "raiseRangeErrorU",
    "raiseRangeErrorF", "raiseRangeErrorI", "raiseIndexError", "raiseIndexError2",
    "raiseIndexError3", "raiseFieldError", "nlvmRaise", "nlvmReraise",
  ]:
    f.addFuncAttribute(g.attrCold)

  # C functions known to not raise exceptions - can't enable for all importc
  # functions because they might take a callback or use a global to cause
  # unwinding :/
  if (sym.originatingModule.name.s, sym.name.s) in noUnwinds:
    f.addFuncAttribute(g.attrNoUnwind)

  if sym.originatingModule.name.s == "system" and g.config.selectedGC notin {gcRegions}:
    template allocsize(size, count: uint32): uint64 =
      uint64(size) shl 32 or uint64(count)

    template allocsize(size: uint32): uint64 =
      allocsize(size, not 0'u32)

    # `allocsize` promises a block of exactly the given size that starts at the
    # returned pointer - accessing memory outside of it, before or after, via
    # that pointer is undefined (https://github.com/llvm/llvm-project/pull/249103).
    # The object allocators return a pointer past a header (`RefHeader` with
    # arc/orc, `Cell` with refc/markAndSweep) that `nimIncRef`, `asgnRef` etc
    # update via that same pointer, so they can't carry the attribute.
    const noAllocsize = not 0'u64

    # TODO this constant should be set based on the _target_, not `nlvm` itself
    const MemAlign =
      when defined(nimMemAlignTiny):
        4
      elif defined(useMalloc):
        when defined(amd64): 16 else: 8
      else:
        16

    # TODO using a constant here results in compile-time differences in hash member
    #      order which is weird
    let allocDefaultAlignedFns = toTable(
      {
        "allocImpl": (AllocFnKindUninitialized, allocsize(0)),
        "allocSharedImpl": (AllocFnKindUninitialized, allocsize(0)),
        "alloc0Impl": (AllocFnKindZeroed, allocsize(0)),
        "allocShared0Impl": (AllocFnKindZeroed, allocsize(0)),
        "newObj": (AllocFnKindZeroed, noAllocsize),
        "newObjRC1": (AllocFnKindZeroed, noAllocsize),
        "newObjNoInit": (AllocFnKindUninitialized, noAllocsize),
        "rawNewObj": (AllocFnKindUninitialized, noAllocsize),
        "alloc": (AllocFnKindUninitialized, allocsize(1)),
        "rawAlloc": (AllocFnKindUninitialized, allocsize(1)),
        "alloc0": (AllocFnKindZeroed, allocsize(1)),
      }
    )

    # TODO using a constant here results in compile-time differences in hash member
    #      order which is weird
    let allocParamAlignedFns = toTable(
      {
        "nimNewObj": (AllocFnKindZeroed, noAllocsize, 1),
        "nimNewObjUninit": (AllocFnKindUninitialized, noAllocsize, 1),
        "alignedAlloc": (AllocFnKindUninitialized, allocsize(0), 1),
        "alignedAlloc0": (AllocFnKindZeroed, allocsize(0), 1),
      }
    )

    if sym.name.s in allocDefaultAlignedFns:
      let attrs = allocDefaultAlignedFns[sym.name.s]
      f.addFuncAttribute(g.lc.createStringAttribute("alloc-family", "nimgc"))
      f.addFuncAttribute(
        g.lc.createEnumAttribute(attrAllockind, AllocFnKindAlloc or attrs[0])
      )
      if attrs[1] != noAllocsize:
        f.addFuncAttribute(g.lc.createEnumAttribute(attrAllocsize, attrs[1]))
      f.addAttributeAtIndex(
        AttributeIndex(AttributeReturnIndex),
        g.lc.createEnumAttribute(attrAlign, MemAlign),
      )
      f.addAttributeAtIndex(AttributeIndex(AttributeReturnIndex), g.attrNonnull)
      f.addAttributeAtIndex(AttributeIndex(AttributeReturnIndex), g.attrNoalias)
    elif sym.name.s in allocParamAlignedFns:
      let attrs = allocParamAlignedFns[sym.name.s]
      f.addFuncAttribute(g.lc.createStringAttribute("alloc-family", "nimgc"))
      f.addFuncAttribute(
        g.lc.createEnumAttribute(
          attrAllockind, AllocFnKindAlloc or AllocFnKindAligned or attrs[0]
        )
      )
      if attrs[1] != noAllocsize:
        f.addFuncAttribute(g.lc.createEnumAttribute(attrAllocsize, attrs[1]))
      f.addAttributeAtIndex(
        AttributeIndex(attrs[2] + 1), g.lc.createEnumAttribute(attrAllocalign, 0)
      )
      f.addAttributeAtIndex(AttributeIndex(AttributeReturnIndex), g.attrNonnull)
      f.addAttributeAtIndex(AttributeIndex(AttributeReturnIndex), g.attrNoalias)
    elif sym.name.s in ["dealloc", "deallocShared"]:
      f.addFuncAttribute(g.attrNoUnwind)
      f.addFuncAttribute(g.lc.createStringAttribute("alloc-family", "nimgc"))
      f.addFuncAttribute(g.lc.createEnumAttribute(attrAllockind, AllocFnKindFree))

      f.addAttributeAtIndex(
        AttributeIndex(typ.len - 1), g.lc.createEnumAttribute(attrAllocptr, 0)
      )
    elif sym.name.s in ["rawDealloc"]:
      f.addFuncAttribute(g.attrNoUnwind)
      f.addFuncAttribute(g.lc.createStringAttribute("alloc-family", "nimgc"))
      f.addFuncAttribute(g.lc.createEnumAttribute(attrAllockind, AllocFnKindFree))
      f.addAttributeAtIndex(
        AttributeIndex(2), g.lc.createEnumAttribute(attrAllocptr, 0)
      )
    elif sym.name.s in ["nimRawDispose"]:
      f.addFuncAttribute(g.attrNoUnwind)
      f.addFuncAttribute(g.lc.createStringAttribute("alloc-family", "nimgc"))
      f.addFuncAttribute(g.lc.createEnumAttribute(attrAllockind, AllocFnKindFree))
      f.addAttributeAtIndex(
        AttributeIndex(1), g.lc.createEnumAttribute(attrAllocptr, 0)
      )

  f

func isWasmEH(c: ConfigRef): bool =
  # WebAssembly only supports the funclet (catchpad/cleanuppad) EH model, not
  # the Itanium landingpad model that the other targets use.
  c.target.targetCPU == cpuWasm32

func isWasmEH(g: LLGen): bool =
  g.config.isWasmEH()

proc genFunction(g: LLGen, s: PSym): LLValue =
  if s.id in g.symbols:
    let
      name = g.llName(s)
      typ = s.typ.skipTypes(abstractInst)
      ty = g.llProcType(typ, typ.callConv == ccClosure, foreign = isForeignProc(s))
    return g.refFunction(g.symbols[s.id], name, ty)

  fillLocOf(s, locProc, s.ast[namePos], OnStack)
  let name = g.llName(s)

  if lfDynamicLib in s.loc.flags:
    let gptr = g.m.addGlobal(g.ptrTy, name)
    gptr.setLinkage(llvm.PrivateLinkage)
    gptr.setInitializer(g.nullPtr)
    let libPath = if s.annex != nil: s.annex.path.strVal else: ""
    g.dynlibLibs.mgetOrPut(libPath, default(g.dynlibLibs.B)).add (name, gptr)
    result = LLValue(v: gptr, storage: s.loc.storage)
    g.symbols[s.id] = result
    return result

  # Some compiler proc's have two syms essentially, because of an importc trick
  # in system.nim...
  if sfImportc in s.flags:
    result = LLValue(v: g.m.getNamedFunction(name))
    if result.v != nil:
      g.symbols[s.id] = result
      return

  let f = g.addNimFunction(s)
  if g.genFakeImpl(s, f):
    f.setLinkage(g.defaultFunctionLinkage())

  result = LLValue(v: f, storage: s.loc.storage)
  g.symbols[s.id] = result

proc genFunctionWithBody(g: LLGen, s: PSym): LLValue =
  var s = s
  if lfImportCompilerProc in s.loc.flags:
    s = magicsys.getCompilerProc(g.graph, s.name.s)

  result = g.genFunction(s)

  if (lfNoDecl in s.loc.flags or {sfImportc, sfInfixCall} * s.flags != {}) and
      lfImportCompilerProc notin s.loc.flags:
    return

  if result.v.countBasicBlocks() != 0:
    return # already has body

  if sfForward in s.flags:
    g.forwardedProcs.add(s)
    return

  if sfImportc in s.flags:
    return

  if s.id in g.done:
    # The body was added in a module that was already passed to orc
    return
  g.done.incl s.id

  let isBpfEntry =
    g.config.isBpfTarget() and {sfExportc, sfCompilerProc} * s.flags == {sfExportc} and
    sfMainModule in getModule(s).flags and (
      let entryName = g.config.getConfigVar("nlvm.bpf.entry", "")
      entryName.len > 0 and g.llName(s) == entryName
    )

  if isBpfEntry:
    result.v.setSection(g.config.getConfigVar("nlvm.bpf.section", ""))
  elif lfExportLib in s.loc.flags:
    result.v.setLinkage(llvm.ExternalLinkage)
    if g.isWasmEH():
      result.v.addFuncAttribute(
        g.lc.createStringAttribute("wasm-export-name", g.llName(s))
      )
      g.used.add result.v
  elif {sfExportc, sfCompilerProc} * s.flags == {sfExportc}:
    result.v.setVisibility(llvm.HiddenVisibility)
  else:
    # Because we generate only one module, we can tag all functions internal,
    # except those that should be importable from c
    # compilerproc are marker exportc to get a stable name, but it doesn't seem
    # they need to be exported to C - this might change if we start supporting
    # dll:s
    result.v.setLinkage(g.defaultFunctionLinkage())

  let
    typ = s.typ.skipTypes(abstractInst)
    f = g.newLLFunc(result.v, s)

  # `funcletPad` lives on the LLFunc, so switching to `f` via withFunc
  # automatically gives the generated body a clean (nil) pad and restores
  # the caller's on exit - a cross-function funclet bundle would be invalid.
  g.withFunc(f):
    var ret: (llvm.TypeRef, llvm.ValueRef)

    discard g.f.startBlock(s.ast, g.section(f, secReturn))

    g.f.options = s.options

    if g.d != nil:
      let arr = g.debugProcType(typ, typ.callConv == ccClosure)
      g.f.ds = g.debugFunction(s, arr, result.v)
    g.debugUpdateLoc(s.ast)

    g.withBlock(g.section(f, secArgs)):
      var i = 0

      # Fake return
      if sfPure notin s.flags and typ[0] != nil:
        let resNode = s.ast[resultPos]
        let res = resNode.sym
        if sfNoInit in s.flags:
          res.incl(sfNoInit)
        if not g.isInvalidReturnType(res.typ):
          let resv = g.genLocal(resNode)
          # The result slot holds the storage type; ret[0] is the value
          # type the caller returns (bool: i1)
          ret = (g.llType(res.typ), resv.v)
          g.initLocalVar(res, res.typ, ret[1], false)
        else:
          let arg = result.v.getParam(i.cuint)
          arg.setValueName("Result")
          g.symbols[res.id] = LLValue(v: arg, lode: resNode)
          i += 1

      # Function arguments

      for param in typ.procParams():
        p("a", param, g.depth + 1)
        p("a", param.sym.typ, g.depth + 2)

        let arg = result.v.getParam(i.cuint)
        arg.setValueName(g.llName(param.sym))

        let symTyp = param.sym.typ.skipTypes({tyGenericInst})
        if skipTypes(symTyp, {tyVar, tyLent, tySink}).kind in {tyOpenArray, tyVarargs}:
          # openArray, regardless if it's var or not, gets passed as two args,
          # data and len - this corresponds to how the cgen passes them - here,
          # we extract the two arguments and stick them in a variable like
          # the rest of the type/load system expects them
          i += 1

          let argLen = result.v.getParam(i.cuint)
          argLen.setValueName(g.llName(param.sym) & "len")

          let av = g.localAlloca(g.llOpenArrayType(), g.nn("arg", arg))
          discard g.buildStore(arg, g.buildOpenArrayDataGEP(av))
          discard g.buildStore(argLen, g.buildOpenArrayLenGEP(av))

          if symTyp.kind in {tyVar, tyLent}:
            let avp = g.localAlloca(g.ptrTy, g.nn("var", av))
            discard g.buildStore(av, avp)

            g.debugVariable(param.sym, avp, i)

            g.symbols[param.sym.id] =
              LLValue(v: avp, lode: param, storage: param.sym.loc.storage)
          else:
            g.debugVariable(param.sym, av, i)

            g.symbols[param.sym.id] =
              LLValue(v: av, lode: param, storage: param.sym.loc.storage)
        else:
          # The argument slot holds the argument in its passed form:
          # a pointer for pass-as-pointer parameters (array/object
          # storage type would be too small to hold it), otherwise the
          # storage type (bool: i8). The typed buildStore below widens
          # an incoming i1 bool into its i8 slot.
          let avTy =
            if g.llPassAsPtr(param.sym, typ[0]):
              g.ptrTy
            else:
              g.llStorageType(symTyp)
          let av = g.localAlloca(avTy, g.nn("arg", arg))
          if not g.llPassAsPtr(param.sym, typ[0]):
            av.setAlignment(cuint g.getBestAlign(symTyp, arg.typeOfX()))

          discard g.buildStore(symTyp, arg, av)

          g.debugVariable(param.sym, av, i + 1)

          g.symbols[param.sym.id] =
            LLValue(v: av, lode: param, storage: param.sym.loc.storage)

        i += 1

      if tfCapturesEnv in typ.flags:
        let arg = result.v.getParam(i.cuint)
        arg.setValueName("ClE_0")
        g.f.clenv = arg

        let ls = lastSon(s.ast[paramsPos])
        g.f.envSym = ls.sym
        let lt = g.llType(ls.sym.typ)
        if g.f.clenv == nil:
          g.config.internalError(s.ast.info, "env missing")
        let lx = g.b.buildBitCast(g.f.clenv, lt, g.nn("ClEnvX"))
        let av = g.localAlloca(lx.typeOfX(), g.nn("ClEnvX.a"))
        discard g.buildStore(lx, av)
        g.symbols[ls.sym.id] = LLValue(v: av)

        g.debugVariable(ls.sym, av, i + 1)
        i += 1

      g.b.buildBrFallthrough(g.section(g.f, secBody))

    g.withBlock(g.section(g.f, secBody)):
      var procBody = transformBody(g.graph, g.idgen, s, {})
      if sfInjectDestructors in s.flags:
        procBody = injectDestructorCalls(g.graph, g.idgen, s, procBody)

      g.genNode(procBody)
      g.b.buildBrFallthrough(g.section(g.f, secReturn))

      g.f.sections[secLastBody] = g.b.getInsertBlock()

    g.withBlock(g.section(g.f, secReturn)):
      if ret[1] != nil:
        # Load the result slot in storage form (bool: i8) and narrow
        # only when the return type is a bool value (i1) - a `lent`
        # bool return is a pointer, not a value.
        let loaded = g.buildLoad2(typ[0], ret[1])
        discard g.b.buildRet(
          if isBoolValueType(typ[0]):
            g.toBoolVal(loaded, typ[0])
          else:
            loaded
        )
      else:
        if sfNoReturn in s.flags:
          discard g.b.buildUnreachable()
        else:
          discard g.b.buildRetVoid()

    g.finalize()

proc getOrdering(n: PNode): llvm.AtomicOrdering =
  if n.kind == nkSym:
    case n.sym.name.s
    of "ATOMIC_RELAXED", "moRelaxed":
      llvm.AtomicOrderingMonotonic
    of "ATOMIC_CONSUME", "moConsume":
      llvm.AtomicOrderingAcquire
    # TODO clang uses this for __atomic_add_fetch, but what about other ops?
    of "ATOMIC_ACQUIRE", "moAcquire":
      llvm.AtomicOrderingAcquire
    of "ATOMIC_RELEASE", "moRelease":
      llvm.AtomicOrderingRelease
    of "ATOMIC_ACQ_REL", "moAcquireRelease":
      llvm.AtomicOrderingAcquireRelease
    of "ATOMIC_SEQ_CST", "moSequentiallyConsistent":
      llvm.AtomicOrderingSequentiallyConsistent
    else:
      llvm.AtomicOrderingSequentiallyConsistent
  else:
    llvm.AtomicOrderingSequentiallyConsistent

proc getWeak(n: PNode): bool =
  if n.kind == nkIntLit:
    n.intVal != 0
  else:
    false

proc atomicValIn(g: LLGen, v: llvm.ValueRef, typ: PType): llvm.ValueRef =
  ## A value destined for atomic memory: bools are widened i1 -> i8
  g.toBoolStorage(v, typ)

proc atomicValOut(g: LLGen, v: llvm.ValueRef, typ: PType): llvm.ValueRef =
  ## A value read back from atomic memory: bools are narrowed i8 -> i1
  g.toBoolVal(v, typ)

proc genAtomicRMW(
    g: LLGen,
    op: llvm.AtomicRMWBinOp,
    p, val: llvm.ValueRef,
    mem: llvm.AtomicOrdering,
    retOld: bool,
): llvm.ValueRef =
  ## n: (p, val, mem) - atomic read-modify-write. Returns the old value, or the
  ## new value when `retNew` (the `atomic*Fetch` vs `atomicFetch*` distinction)
  let old = g.b.buildAtomicRMW(op, p, val, mem, llvm.False)
  if retOld:
    old
  else:
    case op
    of llvm.AtomicRMWBinOpAdd:
      g.b.buildAdd(old, val, g.nn("atomic.new", p))
    of llvm.AtomicRMWBinOpSub:
      g.b.buildSub(old, val, g.nn("atomic.new", p))
    of llvm.AtomicRMWBinOpOr:
      g.b.buildOr(old, val, g.nn("atomic.new", p))
    of llvm.AtomicRMWBinOpAnd:
      g.b.buildAnd(old, val, g.nn("atomic.new", p))
    of llvm.AtomicRMWBinOpXor:
      g.b.buildXor(old, val, g.nn("atomic.new", p))
    of llvm.AtomicRMWBinOpNand:
      g.buildBitnot(g.b.buildAnd(old, val, g.nn("atomic.new.tmp", p)))
    else:
      raiseAssert "Unreachable: " & $op

proc genFakeCall(g: LLGen, n: PNode, o: var LLValue, load: bool): bool =
  let nf = n[0]
  if nf.kind != nkSym:
    return false

  let s = nf.sym
  # overflow-checked integer arithmetic - these are #define'd to
  # overflow-checking builtins (or a plain remainder) in nimbase.h,
  # so lower them to the corresponding LLVM intrinsics
  case s.name.s
  of "nimAddInt", "nimAddInt64", "nimSubInt", "nimSubInt64", "nimMulInt", "nimMulInt64":
    let
      a = g.genNode(n[1], true).v
      b = g.genNode(n[2], true).v
      res = g.genNode(n[3], true).v
      op =
        case s.name.s
        of "nimSubInt", "nimSubInt64": "ssub"
        of "nimMulInt", "nimMulInt64": "smul"
        else: "sadd"
      intrName =
        "llvm." & op & ".with.overflow.i" & $llvm.getIntTypeWidth(a.typeOfX()).int64
      # declare the intrinsic manually - Function::Create sets the
      # intrinsic ID from the name
      aty = a.typeOfX()
      fty =
        llvm.functionType(llvm.structTypeInContext(g.lc, @[aty, g.int1Ty]), @[aty, aty])
      intr = g.m.getOrInsertFunction(intrName, fty)
      r = g.b.buildCall2(fty, intr, @[a, b], g.nn(op & ".ovf", n))
      val = g.b.buildExtractValue(r, 0, g.nn(op & ".val", n))
      flag = g.b.buildExtractValue(r, 1, g.nn(op & ".flag", n))
    discard g.buildStore(val, res)
    o = LLValue(v: flag)
    return true
  of "nimModInt", "nimModInt64":
    # #define'd to a plain remainder in nimbase.h, never overflows
    let
      a = g.genNode(n[1], true).v
      b = g.genNode(n[2], true).v
      res = g.genNode(n[3], true).v
    discard g.buildStore(g.b.buildSRem(a, b, g.nn("srem", n)), res)
    o = LLValue(v: g.constInt1(false))
    return true
  else:
    discard
  case s.originatingModule.name.s
  of "sysatomics":
    case s.name.s
    of "atomicLoadN", "atomicLoad", "atomicStoreN", "atomicStore", "atomicExchangeN",
        "atomicExchange", "atomicCompareExchangeN", "atomicCompareExchange",
        "atomicAddFetch", "atomicSubFetch", "atomicOrFetch", "atomicAndFetch",
        "atomicXorFetch", "atomicNandFetch", "atomicFetchAdd", "atomicFetchSub",
        "atomicFetchOr", "atomicFetchAnd", "atomicFetchXor", "atomicFetchNand":
      let p = g.genNode(n[1], true).v
      case s.name.s
      of "atomicLoadN":
        let
          mem = getOrdering(n[2])
          ld = g.buildLoad2(n[1].typ.elemType, p)
        ld.setOrdering(mem)
        o = LLValue(v: g.atomicValOut(ld, n[1].typ.elemType))
      of "atomicLoad":
        let
          ret = g.genNode(n[2], true).v
          mem = getOrdering(n[3])
          ld = g.buildLoad2(n[1].typ.elemType, p)
        ld.setOrdering(mem)
        discard g.buildStore(ld, ret)
      of "atomicStoreN":
        let
          val = g.atomicValIn(g.genNode(n[2], true).v, n[2].typ)
          mem = getOrdering(n[3])
          ax = g.buildStore(val, p)
        ax.setOrdering(mem)
      of "atomicStore":
        let
          valp = g.genNode(n[2], true).v
          mem = getOrdering(n[3])
          val = g.buildLoad2(n[2].typ.elemType, valp)
          ax = g.buildStore(val, p)
        ax.setOrdering(mem)
      of "atomicExchangeN":
        let
          val = g.genNode(n[2], true).v
          mem = getOrdering(n[3])

        o = LLValue(
          v: g.atomicValOut(
            g.b.buildAtomicRMW(
              llvm.AtomicRMWBinOpXchg, p, g.atomicValIn(val, n[2].typ), mem, llvm.False
            ),
            n[1].typ.elemType,
          )
        )
      of "atomicExchange":
        let
          valp = g.genNode(n[2], true).v
          retp = g.genNode(n[3], true).v
          mem = getOrdering(n[4])
          val = g.buildLoad2(n[2].typ.elemType, valp)
          old = g.b.buildAtomicRMW(
            llvm.AtomicRMWBinOpXchg,
            p,
            g.atomicValIn(val, n[2].typ.elemType),
            mem,
            llvm.False,
          )
        discard g.buildStore(old, retp)
      of "atomicCompareExchangeN", "atomicCompareExchange":
        let
          expectedp = g.genNode(n[2], true).v
          desiredv = g.genNode(n[3], true).v
          desired =
            if s.name.s == "atomicCompareExchangeN":
              g.atomicValIn(desiredv, n[3].typ)
            else:
              g.buildLoad2(n[3].typ.elemType, desiredv)
          weak = getWeak(n[4])
          success = getOrdering(n[5])
          failure = getOrdering(n[6])

          expected = g.buildLoad2(n[2].typ.elemType, expectedp)
          x = g.b.buildAtomicCmpXchg(p, expected, desired, success, failure, llvm.False)
          ok = g.b.buildExtractValue(x, 1.cuint, g.nn("cas.b", n))
          lfail = g.b.appendBasicBlockInContext(g.lc, g.nn("cas.fail", n))
          ldone = g.b.appendBasicBlockInContext(g.lc, g.nn("cas.done", n))

        if weak:
          x.setWeak(llvm.True)

        # on a failed compare-exchange, `*expected` is updated to the actual value
        # at `*p`; on success it is left unchanged
        discard g.b.buildCondBr(ok, ldone, lfail)

        g.b.positionBuilderAtEnd(lfail)

        let loaded = g.b.buildExtractValue(x, 0.cuint, g.nn("cas.b", n))

        discard g.buildStore(loaded, expectedp)
        discard g.b.buildBr(ldone)

        g.b.positionBuilderAtEnd(ldone)

        o = LLValue(v: ok)
      else: # binary operations
        let
          val = g.genNode(n[2], true).v
          mem = getOrdering(n[3])
          op =
            case s.name.s
            of "atomicAddFetch", "atomicFetchAdd":
              llvm.AtomicRMWBinOpAdd
            of "atomicSubFetch", "atomicFetchSub":
              llvm.AtomicRMWBinOpSub
            of "atomicOrFetch", "atomicFetchOr":
              llvm.AtomicRMWBinOpOr
            of "atomicAndFetch", "atomicFetchAnd":
              llvm.AtomicRMWBinOpAnd
            of "atomicXorFetch", "atomicFetchXor":
              llvm.AtomicRMWBinOpXor
            of "atomicNandFetch", "atomicFetchNand":
              llvm.AtomicRMWBinOpNand
            else:
              raiseAssert $s.name.s
          retOld = s.name.s.startsWith("atomicFetch")
        o = LLValue(
          v: g.atomicValOut(
            g.genAtomicRMW(op, p, g.atomicValIn(val, n[2].typ), mem, retOld),
            n[1].typ.elemType,
          )
        )
      return true
    of "atomicTestAndSet":
      # (p, mem): byte test-and-set - set to 1, return whether it was already set
      let
        p = g.genNode(n[1], true).v
        mem = getOrdering(n[2])
        old =
          g.b.buildAtomicRMW(llvm.AtomicRMWBinOpXchg, p, g.nb[true], mem, llvm.False)
        res = g.b.buildICmp(llvm.IntNE, old, g.nb[false], g.nn("tas.res", n))
      o = LLValue(v: res)
      return true
    of "atomicClear":
      # (p, mem): set the byte to 0
      let
        p = g.genNode(n[1], true).v
        mem = getOrdering(n[2])
        x = g.buildStore(g.nb[false], p)
      x.setOrdering(mem)
      return true
    of "atomicThreadFence":
      let mem = getOrdering(n[1])
      o = LLValue(v: g.b.buildFence(mem, llvm.False, ""))
      return true
    of "atomicSignalFence":
      let mem = getOrdering(n[1])
      o = LLValue(v: g.b.buildFence(mem, llvm.True, ""))
      return true
    of "atomicAlwaysLockFree", "atomicIsLockFree":
      # (size, p): x86_64 makes sizes 1, 2, 4, 8 lock-free
      let
        size = g.genNode(n[1], true).v
        ty = size.typeOfX()
        r1 =
          g.b.buildICmp(llvm.IntEQ, size, ty.constInt(1, llvm.False), g.nn("lf.1", n))
        r2 =
          g.b.buildICmp(llvm.IntEQ, size, ty.constInt(2, llvm.False), g.nn("lf.2", n))
        r4 =
          g.b.buildICmp(llvm.IntEQ, size, ty.constInt(4, llvm.False), g.nn("lf.4", n))
        r8 =
          g.b.buildICmp(llvm.IntEQ, size, ty.constInt(8, llvm.False), g.nn("lf.8", n))
        res = g.b.buildOr(
          g.b.buildOr(g.b.buildOr(r1, r2, g.nn("lf.a", n)), r4, g.nn("lf.b", n)),
          r8,
          g.nn("lf.c", n),
        )
      o = LLValue(v: res)
      return true
    of "cas":
      let
        p = g.genNode(n[1], true).v
        expected = g.atomicValIn(g.genNode(n[2], true).v, n[2].typ)
        desired = g.atomicValIn(g.genNode(n[3], true).v, n[3].typ)
        x = g.b.buildAtomicCmpXchg(
          p, expected, desired, llvm.AtomicOrderingSequentiallyConsistent,
          llvm.AtomicOrderingSequentiallyConsistent, llvm.False,
        )
      o = LLValue(v: g.b.buildExtractValue(x, 1.cuint, g.nn("cas.b", n)))
      return true
    of "cpuRelax":
      if g.config.target.targetCPU in [cpuI386, cpuAmd64]:
        # TODO constrain to sse2?
        let
          fty = llvm.functionType(g.voidTy, [])
          f = g.m.getOrInsertFunction("llvm.x86.sse2.pause", fty)

        o = LLValue(v: g.b.buildCall2(fty, f, [], ""))
      return true
  of "system":
    case s.name.s
    of "likelyProc", "unlikelyProc":
      let tmp = g.genNode(n[1], true)
      o = LLValue(v: g.callExpect(tmp.v, s.name.s == "likelyProc", n[1].typ))
      return true
    of "getCurrentException":
      let ax = g.callCompilerProc("nlvmGetCurrentException", [], noInvoke = true)
      o = LLValue(
        v:
          if load:
            ax
          else:
            let tmp = g.localAlloca(ax.typeOfX, g.nn("tmp", ax))
            discard g.buildStore(ax, tmp)
            tmp
      )
      return true
    of "pushCurrentException":
      let tmp = g.genNode(n[1], true)
      discard g.callCompilerProc("nlvmPushCurrentException", [tmp.v], noInvoke = true)

      return true
    of "popCurrentException":
      discard g.callCompilerProc("nlvmPopCurrentException", [], noInvoke = true)

      return true
    of "getCurrentExceptionMsg":
      let ax = g.callCompilerProc("nlvmGetCurrentExceptionMsg", [], noInvoke = true)
      o = LLValue(
        v:
          if load:
            ax
          else:
            let tmp = g.localAlloca(ax.typeOfX, g.nn("tmp", ax))
            discard g.buildStore(ax, tmp)
            tmp
      )
      return true
    of "closureIterSetExc", "setCurrentException":
      let p0 = g.genNode(n[1], true).v
      discard g.callCompilerProc("nlvmSetClosureException", [p0], noInvoke = true)
      return true
    of "abs":
      let p0 = g.genNode(n[1], true).v
      o = LLValue(v: g.callFabs(p0))
      return true
  of "memory":
    case s.name.s
    of "nimCopyMem":
      let p0 = g.genNode(n[1], true).v
      let p1 = g.genNode(n[2], true).v
      let p2 = g.genNode(n[3], true).v

      g.callMemcpy(p0, p1, p2)
      return true
    of "nimSetMem":
      let p0 = g.genNode(n[1], true).v
      let p1 = g.genNode(n[2], true).v
      let p2 = g.genNode(n[3], true).v

      g.callMemset(p0, p1, p2)
      return true
    of "nimZeroMem":
      let p0 = g.genNode(n[1], true).v
      let p2 = g.genNode(n[2], true).v

      g.callMemset(p0, g.constInt8(0), p2)
      return true
  of "hashes":
    case s.name.s
    of "hiXorLo":
      let
        p0 = g.genNode(n[1], true).v
        p1 = g.genNode(n[2], true).v
        tyI128 = g.lc.intTypeInContext(128)
        p0128 = g.b.buildZExt(p0, tyI128, g.nn("hiXorLo.p0"))
        p1128 = g.b.buildZExt(p1, tyI128, g.nn("hiXorLo.p1"))
        prod128 = g.b.buildNUWMul(p0128, p1128, g.nn("hiXorLo.mul"))
        shr128 =
          g.b.buildLShr(prod128, tyI128.constInt(64, llvm.False), g.nn("hiXorLo.shr"))
        xor128 = g.b.buildXor(prod128, shr128, g.nn("hiXorLo.xor"))
      o = LLValue(
        v: g.b.buildTrunc(xor128, g.primitives[tyUInt64], g.nn("hiXorLo.trunc"))
      )
      return true
  of "math":
    case s.name.s
    of "signbit":
      # TODO Big endian for fp128, see https://github.com/llvm/llvm-project/blob/85ec8a9ac141a1807d907b7514546f531007d87d/clang/lib/CodeGen/CGBuiltin.cpp#L617=
      let
        p0 = g.genNode(n[1], true).v
        sz = g.lc.intTypeInContext(g.config.getSize(n[1].typ).cuint * 8)
        asint = g.b.buildBitCast(p0, sz, g.nn("signbit.cast"))
      o = LLValue(
        v: g.b.buildICmp(llvm.IntSLT, asint, sz.constNull(), g.nn("signbit.slt"))
      )
      return true
    of "copysign":
      let
        p0 = g.genNode(n[1], true).v
        p1 = g.genNode(n[2], true).v
      o = LLValue(v: g.callCopysign(p0, p1))
      return true
    of "divmod_c":
      # emit the division directly instead of calling C's div/ldiv/lldiv
      let
        x = g.genNode(n[1], true).v
        y = g.genNode(n[2], true).v
        isU = g.isUnsigned(n[1].typ)
      let
        (quot, rem) =
          if isU:
            (
              g.b.buildUDiv(x, y, g.nn("divmod.quot", n)),
              g.b.buildURem(x, y, g.nn("divmod.rem", n)),
            )
          else:
            (
              g.b.buildSDiv(x, y, g.nn("divmod.quot", n)),
              g.b.buildSRem(x, y, g.nn("divmod.rem", n)),
            )
        retTy = g.llType(n.typ)
        res0 =
          g.b.buildInsertValue(llvm.getUndef(retTy), quot, 0, g.nn("divmod.res", n))
        res = g.b.buildInsertValue(res0, rem, 1, g.nn("divmod.res", n))
      if load:
        o = LLValue(v: res)
      else:
        # the caller wants a pointer (e.g. to copy the struct into a local)
        let v = g.localAlloca(retTy, g.nn("divmod.res.ptr", n))
        discard g.buildStore(res, v)
        o = LLValue(v: v)
      return true
    of "floor", "ceil", "trunc":
      o = LLValue(v: g.callFloatIntrinsic(s.name.s, g.genNode(n[1], true).v))
      return true
    of "isNaN":
      let v = g.genNode(n[1], true).v
      o = LLValue(v: g.b.buildFCmp(llvm.RealUNO, v, v, g.nn("isnan", n)))
      return true
  of "atomics":
    case s.name.s
    of "testAndSet":
      let
        p0 = g.genNode(n[1], false).v
        mem = getOrdering(n[2])
        x = g.b.buildAtomicRMW(llvm.AtomicRMWBinOpXchg, p0, g.nb[true], mem, llvm.False)
        cmp = g.b.buildICmp(llvm.IntNE, x, g.constInt8(0), g.nn("tas.ret"))

      o = LLValue(v: cmp)
      return true
    of "clear":
      let
        p0 = g.genNode(n[1], false).v
        mem = getOrdering(n[2])
        x = g.buildStore(g.nb[false], p0)

      x.setOrdering(mem)
      return true
    of "fence":
      let mem = getOrdering(n[1])
      o = LLValue(v: g.b.buildFence(mem, llvm.False, ""))
      return true
    of "signalFence":
      let mem = getOrdering(n[1])
      o = LLValue(v: g.b.buildFence(mem, llvm.True, ""))
      return true
    of "atomic_load_explicit":
      let
        p0 = g.genNode(n[1], false).v
        mem = getOrdering(n[2])
        ld = g.buildLoad2(n[1].typ.elemType, p0)
      ld.setOrdering(mem)
      o = LLValue(v: g.atomicValOut(ld, n[1].typ.elemType))
      return true
    of "atomic_store_explicit":
      let
        p0 = g.genNode(n[1], false).v
        p1 = g.atomicValIn(g.genNode(n[2], true).v, n[2].typ)
        mem = getOrdering(n[3])
        ax = g.buildStore(p1, p0)
      ax.setOrdering(mem)
      return true
    of "atomic_exchange_explicit":
      let
        p0 = g.genNode(n[1], false).v
        p1 = g.genNode(n[2], true).v
        mem = getOrdering(n[3])
      o = LLValue(
        v: g.atomicValOut(
          g.b.buildAtomicRMW(
            AtomicRMWBinOpXchg, p0, g.atomicValIn(p1, n[2].typ), mem, llvm.False
          ),
          n[1].typ.elemType,
        )
      )
      return true
    of "atomic_compare_exchange_strong_explicit",
        "atomic_compare_exchange_weak_explicit":
      let
        p0 = g.genNode(n[1], true).v
        p1 = g.genNode(n[2], true).v
        p2 = g.genNode(n[3], true).v
        ord1 = getOrdering(n[4])
        ord2 = getOrdering(n[5])
        l1 = g.buildLoad2(n[2].typ.elemType, p1)
        x = g.b.buildAtomicCmpXchg(
          p0, l1, g.atomicValIn(p2, n[3].typ), ord1, ord2, llvm.False
        )
        ok = g.b.buildExtractValue(x, 1.cuint, g.nn("cas.b", n))
        loaded = g.b.buildExtractValue(x, 0.cuint, g.nn("cas.b", n))

      if s.name.s == "atomic_compare_exchange_weak_explicit":
        x.setWeak(llvm.True)
      discard g.buildStore(loaded, p1)

      o = LLValue(v: ok)
      return true
    of "atomic_fetch_add_explicit", "atomic_fetch_sub_explicit",
        "atomic_fetch_and_explicit", "atomic_fetch_or_explicit",
        "atomic_fetch_xor_explicit":
      let
        p0 = g.genNode(n[1], false).v
        p1 = g.genNode(n[2], true).v
        mem = getOrdering(n[3])
        op =
          case s.name.s
          of "atomic_fetch_add_explicit": llvm.AtomicRMWBinOpAdd
          of "atomic_fetch_sub_explicit": llvm.AtomicRMWBinOpSub
          of "atomic_fetch_and_explicit": llvm.AtomicRMWBinOpAnd
          of "atomic_fetch_or_explicit": llvm.AtomicRMWBinOpOr
          else: llvm.AtomicRMWBinOpXor

      o = LLValue(
        v: g.atomicValOut(
          g.b.buildAtomicRMW(op, p0, g.atomicValIn(p1, n[2].typ), mem, llvm.False),
          n[1].typ.elemType,
        )
      )
      return true
  of "endians":
    case s.name.s
    of "builtin_bswap16":
      o = LLValue(v: g.callBSwap(g.genNode(n[1], true).v, 16))
      return true
    of "builtin_bswap32":
      o = LLValue(v: g.callBSwap(g.genNode(n[1], true).v, 32))
      return true
    of "builtin_bswap64":
      o = LLValue(v: g.callBSwap(g.genNode(n[1], true).v, 64))
      return true
  of "bitops":
    case s.name.s
    of "builtin_parity", "builtin_parityll":
      let
        v = g.genNode(n[1], true).v
        retTy = g.llType(n.typ)
        ctpop = g.callCTPop(v, retTy)
      o = LLValue(
        v: g.b.buildAnd(ctpop, retTy.constInt(1, llvm.False), g.nn("parity.and", n))
      )
      return true
    of "builtin_clz", "builtin_clzll":
      o = LLValue(v: g.callCTLZ(g.genNode(n[1], true).v, g.llType(n.typ)))
      return true
    of "builtin_ctz", "builtin_ctzll":
      o = LLValue(v: g.callCTTZ(g.genNode(n[1], true).v, g.llType(n.typ)))
      return true
    of "builtin_ffs", "builtin_ffsll":
      o = LLValue(v: g.callFFS(g.genNode(n[1], true).v, g.llType(n.typ)))
      return true
    of "builtin_rotl8", "builtin_rotl16", "builtin_rotl32", "builtin_rotl64":
      o = LLValue(
        v: g.callRotateIntrinsic(
          "llvm.fshl", g.genNode(n[1], true).v, g.genNode(n[2], true).v
        )
      )
      return true
    of "builtin_rotr8", "builtin_rotr16", "builtin_rotr32", "builtin_rotr64":
      o = LLValue(
        v: g.callRotateIntrinsic(
          "llvm.fshr", g.genNode(n[1], true).v, g.genNode(n[2], true).v
        )
      )
      return true
  of "countbits_impl":
    case s.name.s
    of "builtin_popcount", "builtin_popcountll":
      o = LLValue(v: g.callCTPop(g.genNode(n[1], true).v, g.llType(n.typ)))
      return true

proc genBoundsCheck(g: LLGen, arr, len, a, b: llvm.ValueRef) =
  let
    diff = g.b.buildSub(b, a, g.nn("bc.diff", arr))
    minusOne = constInt(diff.typeOfX, not culonglong(0), llvm.True)
    diffne = g.b.buildICmp(llvm.IntNE, minusOne, diff, g.nn("bc.diffne", arr))
    aok = g.b.buildICmp(llvm.IntUGE, a, len, g.nn("bc.aok", arr))
    bok = g.b.buildICmp(llvm.IntUGE, b, len, g.nn("bc.bok", arr))
    aorb = g.b.buildBinOp(llvm.Or, aok, bok, g.nn("bc.aorb", arr))
    cond = g.b.buildBinOp(llvm.And, diffne, aorb, g.nn("bc.cond", arr))

  g.callRaise(cond, "raiseIndexError")

proc genBoundsCheckArray(g: LLGen, arr, firstOrd, lastOrd, a, b: llvm.ValueRef) =
  # For some reason, these are different
  let
    diff = g.b.buildSub(b, a, g.nn("bca.diff", arr))
    minusOne = constInt(diff.typeOfX, not culonglong(0), llvm.True)
    diffne = g.b.buildICmp(llvm.IntNE, minusOne, diff, g.nn("bca.diffne", arr))
    difflt = g.b.buildICmp(llvm.IntSLT, diff, minusOne, g.nn("bc.diffne", arr))
    alt = g.b.buildICmp(llvm.IntSLT, a, firstOrd, g.nn("bca.alt", arr))
    agt = g.b.buildICmp(llvm.IntSGT, a, lastOrd, g.nn("bca.agt", arr))
    blt = g.b.buildICmp(llvm.IntSLT, b, firstOrd, g.nn("bca.alt", arr))
    bgt = g.b.buildICmp(llvm.IntSGT, b, lastOrd, g.nn("bca.agt", arr))
    or0 = g.b.buildBinOp(llvm.Or, alt, agt, g.nn("bca.or0", arr))
    or1 = g.b.buildBinOp(llvm.Or, or0, blt, g.nn("bca.or1", arr))
    or2 = g.b.buildBinOp(llvm.Or, or1, bgt, g.nn("bca.or2", arr))
    or3 = g.b.buildBinOp(llvm.Or, or2, difflt, g.nn("bca.or3", arr))
    cond = g.b.buildBinOp(llvm.And, diffne, or3, g.nn("bca.cond", arr))

  g.callRaise(cond, "raiseIndexError")

proc buildLoadVar(g: LLGen, typ: PType, v: llvm.ValueRef): llvm.ValueRef =
  if typ.skipTypes(abstractInst).kind in {tyVar, tyLent}:
    # Load the pointee in storage form (bool: i8), lazy as buildLoad2.
    g.buildLoad2(last(typ.skipTypes(abstractInst)), v)
  else:
    v

proc genMagicSlice(g: LLGen, n: PNode, load: bool, formalTyp: PType): LLValue

proc genOpenArrayConv(
    g: LLGen, symTyp: PType, n: PNode
): (llvm.ValueRef, llvm.ValueRef) =
  # TODO when this is an mSlice coming from the parallel transform,
  #      the type of node will be wrong and this code will fail -
  #      see https://github.com/nim-lang/Nim/issues/20958 - we could work
  #      around it here by introducing special mSlice handling, but that seems
  #      wrong...
  let
    # TODO https://github.com/nim-lang/Nim/issues/23945
    n =
      if n.kind == nkWhenStmt:
        n[1][0]
      else:
        n
    # The nkHiddenAddr here may appear with the wrong type, ie tyOpenArray
    # and not tySequence! It doesn't matter for the code though
    typ = n.typ.skipTypes(abstractVar + {tyStatic})

  let (data, len) =
    case typ.kind
    of tyString, tySequence:
      let
        prepareForMutation =
          symTyp.skipTypes(abstractInst).kind in {tyVar} and typ.kind == tyString and
          optSeqDestructors in g.config.globalOptions
        seqTy = g.llSeqPayloadType(typ)
        axp = g.genNode(n, not prepareForMutation)
        ax =
          if prepareForMutation:
            discard g.callCompilerProc("nimPrepareStrMutationV2", [axp.v])
            g.buildLoadValue(g.llType(n.typ), axp).v
          else:
            axp.v
        v = g.buildLoadVar(n.typ, ax)
      (g.getNimSeqDataPtr(seqTy, v), g.loadNimSeqLen(v))
    of tyOpenArray, tyVarargs:
      let a = block:
        var q = skipConv(n)
        var skipped = false
        while q.kind == nkStmtListExpr and q.len > 0:
          skipped = true
          q = q.lastSon
        if getMagic(q) == mSlice:
          # magic: pass slice to openArray:
          if skipped:
            q = skipConv(n)
            while q.kind == nkStmtListExpr and q.len > 0:
              for i in 0 ..< q.len - 1:
                g.genNode(q[i])
              q = q.lastSon
          g.genMagicSlice(q, true, symTyp)
        else:
          g.genNode(n, true)
      let ax = g.buildLoadVar(n.typ, a.v)
      (
        g.b.buildExtractValue(ax, 0, g.nn("p", ax)),
        g.b.buildExtractValue(ax, 1, g.nn("l", ax)),
      )
    of tyArray, tyUncheckedArray:
      var v = g.genNode(n, true).v
      if n.typ.skipTypes(abstractInst).kind in {tyVar, tyLent}:
        let ty = g.llType(typ)
        v = g.buildLoadValue(ty, v)
      (v, g.constNimInt(g.config.lengthOrd(typ)))
    of tyPtr, tyRef:
      case typ.last().kind
      of tyString, tySequence:
        let
          ty = g.llType(typ.last())
          seqTy = g.llSeqPayloadType(typ.last())
        var v = g.genNode(n, true).v
        v = g.buildLoad2(ty, v)
        (g.getNimSeqDataPtr(seqTy, v), g.loadNimSeqLen(v))
      of tyArray:
        (g.genNode(n, true).v, g.constNimInt(g.config.lengthOrd(typ.last)))
      of tyOpenArray, tyVarargs:
        # ptr/ref openArray: load the struct and extract len
        var
          v = g.genNode(n, true).v
          len = g.buildOpenArrayLenGEP(v)
          data = g.buildOpenArrayDataGEP(v)

        (
          g.buildLoad2(g.ptrTy, data, "bbbbbbbb"),
          g.buildLoad2(g.primitives[tyInt], len, "aaaaaaaa"),
        )
      else:
        g.config.internalError(n.info, "Unhandled ref length: " & $typ.last())
        raiseAssert "unreachable"
    else:
      g.config.internalError(n.info, "Unhandled length: " & $typ)
      raiseAssert "unreachable"
  (data, len)

from compiler/aliasanalysis import aliases, AliasKind

proc potentialAlias(n: PNode, potentialWrites: seq[PNode]): bool =
  for p in potentialWrites:
    if p.aliases(n) != no or n.aliases(p) != no:
      return true

proc skipTrivialIndirections(n: PNode): PNode =
  result = n
  while true:
    case result.kind
    of nkDerefExpr, nkHiddenDeref, nkAddr, nkHiddenAddr, nkObjDownConv, nkObjUpConv:
      result = result[0]
    of nkHiddenStdConv, nkHiddenSubConv:
      result = result[1]
    else:
      break

proc getPotentialWrites(n: PNode, mutate: bool, result: var seq[PNode]) =
  case n.kind
  of nkLiterals, nkIdent, nkFormalParams:
    discard
  of nkSym:
    if mutate:
      result.add n
  of nkAsgn, nkFastAsgn, nkSinkAsgn:
    getPotentialWrites(n[0], true, result)
    getPotentialWrites(n[1], mutate, result)
  of nkAddr, nkHiddenAddr:
    getPotentialWrites(n[0], true, result)
  of nkBracketExpr, nkDotExpr, nkCheckedFieldExpr:
    getPotentialWrites(n[0], mutate, result)
  of nkCallKinds:
    case n.getMagic
    of mIncl, mExcl, mInc, mDec, mAppendStrCh, mAppendStrStr, mAppendSeqElem, mAddr,
        mNew, mNewFinalize, mWasMoved, mDestroy:
      getPotentialWrites(n[1], true, result)
      for i in 2 ..< n.len:
        getPotentialWrites(n[i], mutate, result)
    of mSwap:
      for i in 1 ..< n.len:
        getPotentialWrites(n[i], true, result)
    else:
      for i in 1 ..< n.len:
        getPotentialWrites(n[i], mutate, result)
  else:
    for s in n:
      getPotentialWrites(s, mutate, result)

proc getPotentialReads(n: PNode, result: var seq[PNode]) =
  case n.kind
  of nkLiterals, nkIdent, nkFormalParams:
    discard
  of nkSym:
    result.add n
  else:
    for s in n:
      getPotentialReads(s, result)

proc genCallArgs(
    g: LLGen, n: PNode, fxt: llvm.TypeRef, ftyp: PType, extra: int
): seq[llvm.ValueRef] =
  # We must generate temporaries in cases like #14396
  # to keep the strict Left-To-Right evaluation
  var needTmp = newSeq[bool](n.len - 1)
  var potentialWrites: seq[PNode]
  for i in countdown(n.len - 1, 1):
    if n[i].skipTrivialIndirections.kind == nkSym:
      needTmp[i - 1] = potentialAlias(n[i], potentialWrites)
    else:
      #if not ri[i].typ.isCompileTimeOnly:
      var potentialReads: seq[PNode]
      getPotentialReads(n[i], potentialReads)
      for n in potentialReads:
        if not needTmp[i - 1]:
          needTmp[i - 1] = potentialAlias(n, potentialWrites)
      getPotentialWrites(n[i], false, potentialWrites)

  var args: seq[ValueRef] = @[]

  let parTypes = fxt.getParamTypes()
  for i in 1 ..< n.len:
    let
      p = n[i]
      pr = (if p.kind == nkHiddenAddr: p[0] else: p)

    if i >= ftyp.n.len: # varargs like printf, for example
      let v = g.genNode(pr, true).v
      # In some transformations, the compiler produces a call node to a
      # parameterless function, and then adds statements as child nodes where
      # the parameter value expressions would normally go - decidedly, odd -
      # see tautoproc.nim
      if v != nil and v.typeOfX().getTypeKind() != llvm.VoidTypeKind:
        args.add(v)
      continue

    let
      param = ftyp.n[i]
      symTyp = param.sym.typ.skipTypes({tyGenericInst})
    if symTyp.isCompileTimeOnly():
      continue

    if skipTypes(symTyp, abstractVar).kind in {tyOpenArray, tyVarargs}:
      let (data, len) = g.genOpenArrayConv(symTyp, pr)
      args.add([data, len])
    else:
      let pt = parTypes[args.len + extra]
      var v =
        if needTmp[i - 1]:
          let tmp = LLValue(
            v: g.localAlloca(p.typ, g.nn("alias.tmp", n), init = true), storage: OnStack
          )

          let bx = g.genAsgnNode(n[i], p.typ, tmp)
          g.genAssignment(tmp, bx, p.typ, {})
          if g.llPassAsPtr(param.sym, ftyp[0]):
            tmp.v
          else:
            g.buildLoad2(p.typ, tmp.v)
        else:
          g.genNode(p, not g.llPassAsPtr(param.sym, ftyp[0])).v
      # We need to use the type from the function, because with multimethods,
      # it looks like the type in param.sym.typ changes during compilation!
      # seen with tmultim1.nim
      v = g.preCast(g.isUnsigned(p.deepTyp), v, symTyp, pt)
      args.add(v)

  args

proc locationEscapes(g: LLGen, le: PNode, inTryStmt: bool): bool =
  ## Whether the location `le` can be observed by a callee or after an
  ## exception: a global, a location we do not own, a location reached
  ## through a pointer, or (if `inTryStmt`) a local inside a 'try' statement.
  var n = le
  while true:
    # do NOT follow nkHiddenDeref here!
    case n.kind
    of nkSym:
      # we don't own the location so it escapes:
      if n.sym.owner != g.f.sym:
        return true
      elif inTryStmt and n.sym.kind notin {skTemp, skResult}:
        # it is also an observable store if the location is used
        # in 'except' or 'finally' or after the 'try' statement that
        # caught the exception. Compiler temporaries are not observable,
        # see bug #25919. Neither is `result` deemed to be: a partially
        # written `result` is accepted, a stack copy of a huge `result`
        # is not (bug #26835).
        return true
      return false
    of nkDotExpr, nkBracketExpr, nkObjUpConv, nkObjDownConv, nkCheckedFieldExpr:
      n = n[0]
    of nkHiddenStdConv, nkHiddenSubConv, nkConv:
      n = n[1]
    of nkHiddenDeref, nkDerefExpr:
      if nfFreshDeref notin n.flags:
        return true
      # only the local `x` points to the fresh object: it is as observable
      # as `x` is
      n = n[0]
    else:
      # cannot analyse the location; assume the worst
      return true

proc preventNrvo(g: LLGen, dest, le, ri: PNode): bool =
  # from cgen, this detects when it is safe to use an existing memory location
  # to collect results from a call
  if le != nil:
    for i in 1 ..< ri.len:
      let r = ri[i]
      if isPartOf(le, r, {pfStructural}) != arNo:
        return true
    # we use the weaker 'canRaise' here in order to prevent too many
    # annoying warnings, see #14514
    if canRaise(ri[0]) and locationEscapes(g, le, g.f.nestedTryStmts.len > 0):
      message(g.config, le.info, warnObservableStores, $le)
  # bug #19613 prevent dangerous aliasing too:
  if dest != nil and dest != le:
    for i in 1 ..< ri.len:
      let r = ri[i]
      if isPartOf(dest, r, {pfStructural}) != arNo:
        return true

proc genCall(g: LLGen, le, n: PNode, load: bool, dest: LLValue): LLValue =
  # The `dest` variable contains information about the placement of the result of
  # the call - in certain cases, the return value of the function can be
  # placed directly in `dest` in which case the ordinary `LLValue` returned will
  # be `nil`.
  if g.genFakeCall(n, result, load):
    return

  var needsReset = false
  let
    nf = n[namePos]
    ftyp = nf.typ.skipTypes(abstractInstOwned)
    fx = g.genNode(nf, true).v
    cRet = nf.kind == nkSym and g.usesCStructReturn(nf.sym, ftyp)
    fty = g.llProcType(
      ftyp, sret = not cRet, foreign = nf.kind == nkSym and isForeignProc(nf.sym)
    )
    retArgType =
      if ftyp[0] == nil:
        g.voidTy
      else:
        g.llStorageType(ftyp[0])
    retArgs =
      if not cRet and g.isInvalidReturnType(ftyp[0]):
        if dest.v != nil and dest.lode != nil and
            dest.v.typeOfX().getTypeKind == llvm.PointerTypeKind and (
          dest.temp or
          (not (isPartOf(dest.lode, n) != arNo) and not g.preventNrvo(dest.lode, le, n))
        ):
          # a fresh compiler temporary cannot alias the call arguments, so no
          # aliasing analysis is needed. It is  zero-initialized, hence no reset
          # is required either.
          needsReset = not dest.temp
          @[dest.v]
        else:
          @[g.localAlloca(ftyp[0], g.nn("call.res.stack", n), init = true)]
      else:
        @[]
    args = g.genCallArgs(n, fty, ftyp, retArgs.len)
  if needsReset:
    # Reset after process call arguments
    g.callReset(ftyp[0], LLValue(v: retArgs[0]))

  var retty = fty.getReturnType()
  var callres =
    if ftyp.callConv == ccClosure:
      let
        prc = g.b.buildExtractValue(fx, 0, g.nn("call.clo.prc.ptr", n))
        env = g.b.buildExtractValue(fx, 1, g.nn("call.clo.env.ptr", n))
        cfty = g.llProcType(ftyp, true) # Closure function pointer with environment

      if tfIterator in ftyp.flags:
        g.buildCallOrInvoke(cfty, prc, retArgs & args & @[env], g.nn("call.iter", n))
      else:
        # If (dynamic) closure environment is `nil`, call function without it
        let
          clonil = g.b.appendBasicBlockInContext(g.lc, g.nn("call.clo.noenv", n))
          cloenv = g.b.appendBasicBlockInContext(g.lc, g.nn("call.clo.env", n))
          cloend = g.b.appendBasicBlockInContext(g.lc, g.nn("call.clo.end", n))
          cmp = g.b.buildICmp(
            llvm.IntEQ, env, env.typeOfX().constNull(), g.nn("call.clo.noenv", n)
          )

        discard g.b.buildCondBr(cmp, clonil, cloenv)

        g.b.positionBuilderAtEnd(clonil)

        let res =
          g.buildCallOrInvokeBr(fty, prc, cloend, retArgs & args, g.nn("call.clo", n))

        g.b.positionBuilderAtEnd(cloenv)

        let cres = g.buildCallOrInvokeBr(
          cfty, prc, cloend, retArgs & args & @[env], g.nn("call.clo", n)
        )

        g.b.positionBuilderAtEnd(cloend)

        if retty.getTypeKind() != llvm.VoidTypeKind:
          let phi = g.b.buildPHI(res.typeOfX(), g.nn("call.clo.res", n))
          phi.addIncoming([res, cres], [clonil, cloenv])
          phi
        else:
          nil
    else:
      g.buildCallOrInvoke(fty, fx, retArgs & args, g.nn("call.res", n))

  # C ABI: an 8-byte all-integer struct is returned in a single RAX (as i64);
  # store the i64 result into a struct-typed slot and load it back as a struct
  # (the layouts match) - LLVM forbids bitcasting to/from aggregate types.
  if cRet and retty.getTypeKind() == llvm.IntegerTypeKind and
      retArgType.getTypeKind() == llvm.StructTypeKind:
    let v = g.localAlloca(retArgType, g.nn("call.res.cstruct", n))
    discard g.buildStore(callres, v)
    callres = g.buildLoad2(retArgType, v, g.nn("call.res.cstruct.load", n))
    retty = retArgType

  # Foreign procs return a bool as a byte; callers see an i1 value
  if callres != nil and ftyp[0] != nil and isBoolValueType(ftyp[0]) and retty == g.int8Ty:
    callres = g.toBoolVal(callres, ftyp[0])
    retty = g.int1Ty

  if (retty.getTypeKind() != llvm.VoidTypeKind and not load):
    # if the originator of the call wants a pointer, we'll have
    # to create one for them - this is interesting for example
    # when a struct is returned "by value"
    let v = g.localAlloca(g.llStorageType(ftyp[0]), g.nn("call.res.ptr", n))
    discard g.buildStore(ftyp[0], callres, v)
    LLValue(v: v)
  elif (retty.getTypeKind() == llvm.ArrayTypeKind):
    let v = g.localAlloca(g.llStorageType(ftyp[0]), g.nn("call.res.ptr", n))
    discard g.buildStore(ftyp[0], callres, v)
    g.maybeLoadValue(retty, LLValue(v: v), load)
  elif retArgs.len > 0:
    if retArgs[0] == dest.v: # Consumed by RVO
      LLValue()
    else:
      g.maybeLoadValue(retArgType, LLValue(v: retArgs[0]), load)
  else:
    LLValue(v: callres)

proc genMagicCall(g: LLGen, n: PNode, load: bool, dest: LLValue): LLValue =
  let s = n[namePos].sym
  if lfNoDecl notin s.loc.flags:
    let m = g.graph.getCompilerProc($s.loc.snippet)
    if m == nil:
      g.config.internalError(n.info, "Missing magic: " & $s.loc.snippet)
    discard g.genFunctionWithBody(m)

  g.genCall(nil, n, load, dest)

proc genRefAssign(g: LLGen, dest: LLValue, src: llvm.ValueRef) =
  if (dest.storage == OnStack and g.config.selectedGC != gcGo) or
      not usesWriteBarrier(g.config):
    discard g.buildStore(src, dest.v)
  elif dest.storage == OnHeap:
    g.callAsgnRef(dest.v, src)
  else:
    g.callUnsureAsgnRef(dest.v, src)

proc callGenericAssign(
    g: LLGen, dest, src: LLValue, typ: PType, flags: TAssignmentFlags
) =
  if optSeqDestructors in g.config.globalOptions:
    g.callMemcpy(
      dest.v, src.v, g.constStoreSize(g.llType(typ.skipTypes(abstractVarRange)))
    )
  elif (needToCopy notin flags or tfShallow in typ.skipTypes(abstractVarRange).flags) and
      src.storage != OnStatic:
    if (dest.storage == OnStack and g.config.selectedGC != gcGo) or
        not usesWriteBarrier(g.config):
      g.callMemcpy(
        dest.v, src.v, g.constStoreSize(g.llType(typ.skipTypes(abstractVarRange)))
      )
    else:
      g.callAssign(typ, dest.v, src.v, g.constInt1(true))
  else:
    g.callAssign(typ, dest.v, src.v, g.constInt1(false))

proc genAssignment(g: LLGen, dest, src: LLValue, typ: PType, flags: TAssignmentFlags) =
  # Assign src to dest - src needs to be a value or pointer depending on what
  # loadAssignment returns for `typ`
  if src.v == nil or src.v.typeOfX().getTypeKind() == llvm.VoidTypeKind:
    # When RVO kicks in or when a branch of a control-flow expression that is
    # guaranteed to not be returned from but still has to be generated,
    # we may end up with a nil here
    return
  let
    typ = typ.skipTypes(abstractRange + tyUserTypeClasses + {tyStatic})
    # The destination is storage: convert the source to the storage type
    # here (i1 -> i8 only when the source is a computed bool value; an
    # i8 loaded from another location passes through untouched)
    ty = g.llStorageType(typ)

  case typ.kind
  of tyRef:
    g.genRefAssign(dest, src.v)
  of tySequence:
    if optSeqDestructors in g.config.globalOptions:
      discard g.buildStore(src.v, dest.v)
    elif (needToCopy notin flags and src.storage != OnStatic) or canMove(g, src.lode):
      g.genRefAssign(dest, src.v)
    else:
      let srctmp = g.localAlloca(g.ptrTy, g.nn("tmp", src.v))
      discard g.buildStore(src.v, srctmp)
      g.callAssign(typ, dest.v, srctmp, g.constInt1(false))
  of tyString:
    if optSeqDestructors in g.config.globalOptions:
      discard g.buildStore(src.v, dest.v)
    elif ({needToCopy, needToCopySinkParam} * flags == {} and src.storage != OnStatic) or
        canMove(g, src.lode):
      g.genRefAssign(dest, src.v)
    else:
      if (dest.storage == OnStack and g.config.selectedGC != gcGo) or
          not usesWriteBarrier(g.config):
        let srcc = g.callCompilerProc("copyString", [src.v])
        discard g.buildStore(srcc, dest.v)
      elif dest.storage == OnHeap:
        let destl = g.buildLoad2(ty, dest.v)
        let srcc = g.callCompilerProc("copyStringRC1", [src.v])
        discard g.buildStore(srcc, dest.v)
        g.withNotNil(destl):
          discard g.callCompilerProc("nimGCunrefNoCycle", [destl], noInvoke = true)
      else:
        let srcc = g.callCompilerProc("copyString", [src.v])
        g.callUnsureAsgnRef(dest.v, srcc)
  of tyProc:
    if typ.containsGarbageCollectedRef():
      # TODO this is a hack to work around "automatic" conversion between
      #      function pointers and closures with nil environment - it
      #      probably needs improvement
      if src.v.typeOfX.getTypeKind() == llvm.PointerTypeKind:
        let destp = g.buildClosurePrcGEP(dest.v)
        discard g.buildStore(src.v, destp)
        let deste = g.buildClosureEnvGEP(dest.v)
        g.genRefAssign(LLValue(v: deste, storage: dest.storage), g.nullPtr)
      else:
        let
          destp = g.buildClosurePrcGEP(dest.v)
          srcp = g.b.buildExtractValue(src, 0, g.nn("asgnr.p", src))
        discard g.buildStore(srcp.v, destp)

        let
          deste = g.buildClosureEnvGEP(dest.v)
          srce = g.b.buildExtractValue(src, 1, g.nn("asgnr.e", src))
        g.genRefAssign(LLValue(v: deste, storage: dest.storage), srce.v)
    else:
      discard g.buildStore(g.b.buildBitCast(src.v, ty, g.nn("asgnr.xc")), dest.v)
  of tyOpenArray:
    discard g.buildStore(src.v, dest.v)
  of tyTuple, tyArray:
    if typ.supportsCopyMem():
      g.callMemcpy(dest.v, src.v, g.constStoreSize(ty))
    else:
      g.callGenericAssign(dest, src, typ, flags)
  of tyObject:
    if typ.supportsCopyMem() and typ.isObjLackingTypeField():
      g.callMemcpy(dest.v, src.v, g.constStoreSize(ty))
    else:
      g.callGenericAssign(dest, src, typ, flags)
  of tySet:
    let size = g.config.getSize(typ)

    if size <= 8:
      discard g.buildStore(src.v, dest.v)
    else:
      g.callMemcpy(dest.v, src.v, g.constStoreSize(ty))
  of tyPtr,
      tyPointer,
      tyChar,
      tyBool,
      tyEnum,
      tyCString,
      tyInt .. tyUInt64,
      tyRange,
      tyVar,
      tyLent,
      tyNil:
    # Typed store converts value form to storage form (bool: i1 -> i8)
    discard g.buildStore(typ, src.v, dest.v)
  else:
    g.config.internalError("genAssignment: " & $typ.kind)

proc loadAssignment(g: LLGen, typ: PType): bool =
  # Depending on the type, either a pointer or a value should be passed to
  # the right-hand side in genAssignment
  let ty = typ.skipTypes(abstractRange + tyUserTypeClasses + {tyStatic})
  case ty.kind
  of tyRef:
    true
  of tySequence:
    true
  of tyString:
    true
  of tyProc:
    true
  of tyTuple, tyArray:
    false
  of tyObject:
    false
  of tyOpenArray, tyVarargs:
    true
  of tySet:
    let size = g.config.getSize(ty)

    if size <= 8: true else: false
  of tyPtr,
      tyPointer,
      tyChar,
      tyBool,
      tyEnum,
      tyCString,
      tyInt .. tyUInt64,
      tyRange,
      tyVar,
      tyLent:
    true
  of tyNil:
    true
  else:
    g.config.internalError("loadAssignment: " & $typ)
    false

proc genAsgnNode(g: LLGen, n: PNode, typ: PType, dest: LLValue): LLValue =
  # genNode, but for use as RHS in a call to genAssignment - requires special
  # care to convert things to openArray since this is not handled by the AST
  # typ is the destination type
  if skipTypes(typ, abstractInst).kind in {tyOpenArray, tyVarargs}:
    let (data, len) = g.genOpenArrayConv(typ, n)
    LLValue(v: g.buildOpenArray(data, len), lode: n)
  else:
    let load = g.loadAssignment(typ)
    g.genNode(n, load, dest)

proc isSeqLike(n: PNode): bool =
  case n.kind
  of nkStrLit .. nkTripleStrLit:
    true
  of nkExprEqExpr, nkExprColonExpr, nkHiddenStdConv, nkHiddenSubConv:
    n[1].isSeqLike()
  else:
    n.typ.skipTypes(irrelevantForBackend).kind == tySequence

proc genConstInitializer(g: LLGen, n: PNode, originalType: PType): llvm.ValueRef

proc genConstSet(g: LLGen, n: PNode, typ: PType): llvm.ValueRef =
  assert n.kind == nkCurly
  let
    size = g.config.getSize(typ)
    cs = g.config.toBitSet(n)
  if size <= 8:
    g.constInt(size * 8, cs.bitSetToWord(size.int))
  else:
    proc ci8(v: byte): llvm.ValueRef =
      g.constUInt8(v)

    llvm.constArray(g.primitives[tyUInt8], cs.map(ci8))

proc genConstArray(g: LLGen, n: PNode): llvm.ValueRef =
  let
    typ = n.typ.skipTypes(irrelevantForBackend)
    ty = g.llType(typ)
  if typ.elemType.kind == tyEmpty or n.len == 0:
    ty.constNull()
  else:
    let et = g.llStorageType(typ.elemType)
    var vals = newSeq[llvm.ValueRef](n.len)
    for i, s in n.sons:
      vals[i] = g.genConstInitializer(s, s.typ)
    constArray(et, vals)

proc genConstSeq(g: LLGen, n: PNode, typ: PType): llvm.ValueRef =
  if typ.elemType.kind == tyEmpty or n.len == 0:
    g.llType(typ).constNull()
  else:
    var vals = newSeq[llvm.ValueRef](n.len)
    for i, s in n.sons:
      vals[i] = g.genConstInitializer(s, s.typ)
    let
      ll = g.constNimInt(vals.len)
      cap = g.constNimInt(vals.len + g.strLitFlag)
      et = g.llStorageType(typ.elemType)
      s = constArray(et, vals)
    if optSeqDestructors in g.config.globalOptions:
      let
        payload = llvm.constStructInContext(g.lc, [cap, s])
        lit = g.m.addPrivateConstant(payload, g.nn(".seq", n))
        ty = g.llType(typ)
      llvm.constNamedStruct(ty, [ll, lit])
    else:
      let
        x = llvm.constNamedStruct(g.llGenericSeqType(), [ll, cap])
        payload = llvm.constStructInContext(g.lc, [x, s])
      g.m.addPrivateConstant(payload, g.nn(".seq", n))

proc genConstObjConstrFields(
    g: LLGen,
    typ: PType,
    obj, val: PNode,
    mapper: var FieldMapper,
    vals: var seq[llvm.ValueRef],
) =
  case obj.kind
  of nkRecList:
    for it in obj.sons:
      g.genConstObjConstrFields(typ, it, val, mapper, vals)
  of nkRecCase:
    raiseAssert "TODO"
  of nkSym:
    let field = obj.sym
    if not field.typ.isEmptyType():
      let idx = g.addField(mapper, g.llStorageType(field.typ), field.typ)
      for i in 1 ..< val.len:
        if val[i].kind == nkExprColonExpr:
          assert val[i][0].kind == nkSym,
            "illformed object constr; the field is not a sym"
          if val[i][0].sym.name.id == field.name.id:
            vals[idx] = g.genConstInitializer(val[i][1], field.typ)
            return
        elif i == field.position:
          vals[idx] = g.genConstInitializer(val[i], field.typ)
          return
      # not found, produce default value:
      # g.getDefaultValue(p, field.typ, info, result)
      vals[idx] = g.llStorageType(field.typ).constNull()
      return
  else:
    g.config.localError(val.info, "cannot create null element for: " & $obj)

proc genConstObjConstr(g: LLGen, n: PNode, orig, typ: PType): llvm.ValueRef =
  if typ.kind == tyRef:
    g.config.internalError(n.info, "no const objs with refs")

  let ty = g.llType(typ)
  var vals = newSeq[llvm.ValueRef](ty.countStructElementTypes())

  var base = typ.baseClass
  var mapper = FieldMapper(packed: tfPacked in typ.flags)

  if base != nil:
    base = skipTypes(base, skipPtrs)
    let idx = g.addField(mapper, g.llStorageType(base), base)
    vals[idx] = g.genConstObjConstr(n, orig, base)
  elif typ.hasMTypeField():
    let idx = g.addField(mapper, g.ptrTy, int(g.ptrBits div 8), int(g.ptrBits div 8))
    vals[idx] = g.genTypeInfo(orig)

  g.genConstObjConstrFields(typ, typ.n, n, mapper, vals)

  # Top up object with defaults - in particular, this fills in alignment and
  # size padding
  for i in 0 ..< vals.len:
    if isNil(vals[i]):
      vals[i] = ty.structGetTypeAtIndex(i.cuint).constNull()
  constNamedStruct(ty, vals)

proc genConstTupleConstr(g: LLGen, n: PNode, typ: PType): llvm.ValueRef =
  let ty = g.llType(typ)

  var
    mapper = FieldMapper(packed: tfPacked in typ.flags)
    vals = newSeq[llvm.ValueRef](ty.countStructElementTypes())
  for i, tf in typ.ikids:
    if tf.isEmptyType():
      continue

    let
      idx = g.addField(mapper, g.llStorageType(tf), tf)
      nf = n[i]
    vals[idx] = g.genConstInitializer(
      if nf.kind == nkExprColonExpr:
        nf[1]
      else:
        nf,
      tf,
    )

  # Top up object with defaults - in particular, this fills in alignment and
  # size padding
  for i in 0 ..< vals.len:
    if isNil(vals[i]):
      vals[i] = ty.structGetTypeAtIndex(i.cuint).constNull()

  constNamedStruct(ty, vals)

proc genConstInitializer(g: LLGen, n: PNode, originalType: PType): llvm.ValueRef =
  case n.kind
  of nkHiddenStdConv, nkHiddenSubConv:
    g.genConstInitializer(n[1], n.typ)
  else:
    let typ = originalType.skipTypes(abstractInstOwned + {tyStatic})

    case typ.kind
    of tySet:
      g.genConstSet(n, typ)
    of tySequence:
      g.genConstSeq(n, typ)
    of tyProc:
      if typ.callConv == ccClosure and n.safeLen > 1:
        doAssert n[1].kind == nkNilLit
        llvm.constNamedStruct(g.llType(typ), [g.genNode(n[0], true).v, g.nullPtr])
      else:
        g.genNode(n, true).v
    of tyArray, tyVarargs:
      g.genConstArray(n)
    of tyTuple:
      g.genConstTupleConstr(n, typ)
    of tyOpenArray:
      if n.kind != nkBracket:
        g.config.internalError(
          n.info, "const openArray expression is not an array construction"
        )

      let
        payload = g.genConstArray(n)
        lit = g.m.addPrivateConstant(payload, g.nn(".oa", n))
      llvm.constNamedStruct(g.llOpenArrayType(), [lit, g.constInt64(n.len)])
    of tyObject:
      g.genConstObjConstr(n, typ, typ)
    else:
      let v = g.genNode(n, true).v
      if isBoolType(typ):
        g.toBoolStorage(v, typ)
      else:
        v

proc genFakeConstInitializer(g: LLGen, typ: PType, constr: PNode, v: LLValue)

proc caseObjDefaultBranch(obj: PNode, branch: Int128): int =
  # From ccgexprs
  for i in 1 ..< obj.len:
    for j in 0 .. obj[i].len - 2:
      if obj[i][j].kind == nkRange:
        let x = getOrdValue(obj[i][j][0])
        let y = getOrdValue(obj[i][j][1])
        if branch >= x and branch <= y:
          return i
      elif getOrdValue(obj[i][j]) == branch:
        return i
    if obj[i].len == 1:
      # else branch
      return i
  assert(false, "unreachable")

proc genFakeConstInitializerFields(
    g: LLGen,
    mapper: var FieldMapper,
    n: PNode,
    ty: llvm.TypeRef,
    constr: PNode,
    v: LLValue,
    union = false,
) =
  if n == nil:
    return
  case n.kind
  of nkRecList:
    for child in n:
      g.genFakeConstInitializerFields(mapper, child, ty, constr, v, union)
  of nkRecCase:
    var branchOrd = Zero
    if constr != nil:
      ## find kind value, default is zero if not specified
      for i in 1 ..< constr.len:
        if constr[i].kind == nkExprColonExpr:
          if constr[i][0].sym.name.id == n[0].sym.name.id:
            branchOrd = getOrdValue(constr[i][1])
            break
        elif i == n[0].sym.position:
          branchOrd = getOrdValue(constr[i])
          break
    let
      selectedBranch = caseObjDefaultBranch(n, branchOrd)
      branch = n[selectedBranch]
      tags = n[0].sym
      tagTy = g.llStorageType(tags.typ)
      tagElement = g.addField(mapper, tagTy, tags)
      tagGEP = g.b.buildStructGEP2(ty, v, cuint tagElement, g.nn("const.branch", v))

    discard
      g.buildStore(constInt(tagTy, branchOrd.toInt().culonglong, llvm.False), tagGEP.v)

    let
      maxAlign = foldl(1 ..< n.len, max(a, g.maxAlign(n[b].lastSon)), 1)
      storeTy = g.lc.getTypeByName2(caseTypeName(ty, tags, 0))
      storeElement = g.addField(
        mapper, storeTy, g.m.getModuleDataLayout().aBISizeOfType(storeTy).int, maxAlign
      )
      storeGEP = g.b.buildStructGEP2(ty, v, cuint storeElement, g.nn("const.branch", v))
      branchTy = g.lc.getTypeByName2(caseTypeName(ty, tags, selectedBranch))

    var recMapper = FieldMapper(packed: mapper.packed)
    g.genFakeConstInitializerFields(
      recMapper, branch.lastSon, branchTy, constr, storeGEP
    )
  of nkSym:
    let field = n.sym
    if field.typ.isEmptyType():
      return

    # Unions are laid out as a single blob element (see unionStore): all
    # members live at index 0, so GEPing with the mapper's advancing
    # index would go out of bounds (bug: timportc_field_init.nim).
    let element =
      if union:
        0
      else:
        g.addField(mapper, g.llStorageType(field.typ), field)
    # TODO This will result in out-of-order execution of the init funcs - not
    #      ideal but...
    if constr != nil:
      var init: PNode
      for i in 1 ..< constr.len:
        if constr[i].kind == nkExprColonExpr:
          if constr[i][0].sym.name.id == field.name.id:
            init = constr[i][1]
            break
        elif i == field.position:
          init = constr[i]
          break

      if init != nil and init.kind != nkEmpty:
        g.debugUpdateLoc(field)
        let fieldGEP = g.b.buildStructGEP2(ty, v, cuint element, g.nn("const", field))

        g.genFakeConstInitializer(field.typ, init, fieldGEP)
  else:
    g.config.internalError("Unexpected kind in genResetFields: " & $n.kind)

proc genFakeConstInitializer(g: LLGen, typ: PType, constr: PNode, v: LLValue) =
  # case objects and other special cases need special const inits - annoyingly,
  # the object constructor in the AST contains initializers also for the
  # inactive case branches meaning it's a mess to create an initializer
  # TODO for case objects in particular, we could generate a true constant
  #      but it's messy with padding
  let typ = typ.skipTypes(abstractRange + tyUserTypeClasses + {tyStatic})
  case typ.kind
  of tyObject:
    let ty = g.llType(typ)
    var mapper = FieldMapper(packed: tfPacked in typ.flags)

    if typ[0] != nil:
      let supTyp = typ[0].skipTypes(skipPtrs)
      discard g.addField(mapper, g.llStorageType(supTyp), supTyp)
      g.genFakeConstInitializer(supTyp, constr, v)
    elif typ.hasMTypeField: # Skip m_type in inheritable root object
      discard g.addField(mapper, g.ptrTy, int(g.ptrBits div 8), int(g.ptrBits div 8))

    g.genFakeConstInitializerFields(mapper, typ.n, ty, constr, v, tfUnion in typ.flags)
  of tyTuple:
    let ty = g.llType(typ)
    var mapper = FieldMapper(packed: tfPacked in typ.flags)

    g.genFakeConstInitializerFields(mapper, typ.n, ty, constr, v)
  of tyArray:
    if constr != nil:
      let ty = g.llType(typ)
      doAssert constr.kind == nkBracket, $constr.kind
      for i in 0 ..< constr.len:
        let gep = g.b.buildInboundsGEP2(
          ty, v, [g.gep0, g.constGEPIdx(i)], g.nn("bracket.n", constr)
        )
        g.genFakeConstInitializer(typ.elemType, constr[i], gep)
  else:
    # TODO this doesn't work when case objects are nested .. for that, what's
    #      needed really is to make proper constants or fix genNodeObjConstr or
    #      fix upstream
    let bx = g.genAsgnNode(constr, typ, v)

    g.genAssignment(v, bx, typ, {})

proc genConst(g: LLGen, n: PNode): LLValue =
  let
    sym = n.sym
    init = sym.astdef

  if sym.id in g.symbols:
    let
      name = g.llName(sym)
      ty = g.llStorageType(sym.typ)
    return g.refGlobal(g.symbols[sym.id], name, ty)

  if init.isDeepConstExprLL():
    result = g.genGlobal(n, true)

    let ci = g.genConstInitializer(init, n.sym.typ)
    if ci == nil:
      g.config.internalError(n.info, "Unable to generate const initializer: " & $init)

    # TODO when enabled, ptr equality checks (for example in isObj) get
    #      optimized away - need to consider when it's safe
    # result.setUnnamedAddr(llvm.True)

    result.v.setInitializer(ci)
    return

  if sfGlobal in sym.flags:
    result = g.genGlobal(n, false)
    g.registerGcRoot(sym, result.v)

    # Initialize global in init function
    let initFunc = g.getInitFunc()

    if initFunc.sections[secLastPreinit] == nil:
      initFunc.sections[secLastPreinit] = g.section(initFunc, secPreinit)

    g.withFunc(initFunc):
      g.debugUpdateLoc(sym)
      g.withBlock(g.section(initFunc, secLastPreinit)):
        # Avoid using the wrong exception handling context when initializing
        # globals..
        # TODO use the right exception handling context
        let nts = g.f.nestedTryStmts
        g.f.nestedTryStmts = @[]

        g.genFakeConstInitializer(sym.typ, init, result)

        initFunc.sections[secLastPreinit] = g.b.getInsertBlock()
        g.f.nestedTryStmts = nts
  else:
    # Some initializers expect value to be null, so we always set it so
    result = LLValue(v: g.localAlloca(sym, init = true), storage: OnStack)

    if init.kind != nkEmpty:
      g.genFakeConstInitializer(sym.typ, init, result)

    g.symbols[sym.id] = result

proc genCallOrNode(g: LLGen, le, ri: PNode, ax: LLValue): LLValue =
  if ri.kind in nkCallKinds and (ri[0].kind != nkSym or ri[0].sym.magic == mNone):
    let lx = g.loadAssignment(le.typ)
    g.genCall(le, ri, lx, ax)
  else:
    g.genAsgnNode(ri, le.typ, ax)

proc reportLargeStackObject(g: LLGen, t: PType, what: string, info: TLineInfo) =
  ## `--reportLargeStackObjects:N`: stack objects of at least N bytes are
  ## reported, they easily overflow the stack.
  let limit = g.config.largeStackObjectSize
  if limit > 0:
    let size = g.config.getSize(t)
    if size >= limit:
      let info =
        if info.fileIndex != InvalidFileIdx:
          info
        elif g.f != nil and g.f.sym != nil:
          g.f.sym.info
        else:
          g.module.sym.info
      message(
        g.config,
        info,
        warnLargeStackObject,
        what & " of type '" & typeToString(t) & "' occupies " & $size &
          " bytes of stack space",
      )

proc genSingleVar(g: LLGen, v: PSym, vn, value: PNode) =
  if sfGoto in v.flags:
    g.config.internalError(vn.info, "Goto vars not supported")

  if sfGlobal notin v.flags:
    g.reportLargeStackObject(v.typ, "local variable '" & v.name.s & "'", vn.info)

  let x =
    if sfGlobal in v.flags:
      if v.flags * {sfImportc, sfExportc} == {sfImportc} and value.kind == nkEmpty and
          v.loc.flags * {lfHeader, lfNoDecl} != {}:
        return

      let
        isConstInit = g.f.withinLoop == 0 and value.isDeepConstExprLL()
        isConst = isConstInit and v.kind == skLet
      if g.config.isBpfTarget() and value.kind != nkEmpty and not isConstInit:
        g.config.internalError(
          vn.info, "BPF global initializers must be compile-time constants"
        )
      let tmp = g.genGlobal(vn, isConst)

      if isConstInit and (v.kind == skLet or not containsGarbageCollectedRef(v.typ)):
        let ci = g.genConstInitializer(value, v.typ)
        if ci == nil:
          g.config.internalError(
            vn.info, "Unable to generate const initializer: " & $value
          )

        # TODO when enabled, ptr equality checks (for example in isObj) get
        #      optimized away - need to consider when it's safe
        # result.setUnnamedAddr(llvm.True)
        tmp.v.setInitializer(ci)
        return

      g.genObjectInit(v.typ, tmp.v)
      g.registerGcRoot(v, tmp.v)
      # oddly, variables in a loop in the global scope are tagged "global" even
      # though they're local to the looping block, so they must be reset here.
      # An explicit '{.global.}' of a routine instead carries sfPure next to
      # sfGlobal (pragmas.nim wGlobal) and is initialised only once through the
      # sfPure path below; resetting it on every iteration would wipe the global
      # (tests/arc/t26247.nim).
      if g.f.withinLoop > 0 and sfPure notin v.flags:
        g.callReset(v.typ, tmp)

      if value.kind != nkEmpty and sfPure in v.flags:
        # Globals marked {.global.} get an `sfPure` flag and are initialized
        # before other globals
        let initFunc = g.getInitFunc()

        if initFunc.sections[secLastPreinit] == nil:
          initFunc.sections[secLastPreinit] = g.section(initFunc, secPreinit)

        g.withFunc(initFunc):
          g.debugUpdateLoc(v)
          g.withBlock(g.section(initFunc, secLastPreinit)):
            # Avoid using the wrong exception handling context when initializing
            # globals..
            # TODO use the right exception handling context
            let nts = g.f.nestedTryStmts
            g.f.nestedTryStmts = @[]

            let bx = g.genAsgnNode(value, v.typ, tmp)
            g.genAssignment(tmp, bx, v.typ, v.assignCopy)
            initFunc.sections[secLastPreinit] = g.b.getInsertBlock()
            g.f.nestedTryStmts = nts
        LLValue()
      else:
        tmp
    else:
      let tmp = g.genLocal(vn)
      g.initLocalVar(v, v.typ, tmp.v, g.isAssignedImmediately(value))

      tmp

  if value.kind != nkEmpty and x.v != nil:
    let bx = g.genCallOrNode(vn, value, x)
    g.genAssignment(x, bx, v.typ, v.assignCopy)

proc genSingleVar(g: LLGen, a: PNode) =
  let v = a[0].sym
  if sfCompileTime in v.flags:
    if sfGlobal in v.flags and g.f.sym != nil and g.f.sym.kind == skProc:
      discard
    else:
      return
  genSingleVar(g, v, a[0], a[2])

proc genClosureVar(g: LLGen, n: PNode) =
  let x = g.genNode(n[0], false)

  if n[2].kind == nkEmpty:
    if sfNoInit notin n[0][1].sym.flags:
      if optSeqDestructors notin g.config.globalOptions and
          n[0].typ.skipTypes(abstractInst).kind notin {tyVar, tyLent}:
        # refc: the env field can still hold the refs of a previous loop
        # iteration, it is not a fresh location (#26706)
        g.callReset(n[0].typ, x)
      else:
        g.buildStoreNull(g.llType(n[0].typ), x.v)
        g.genObjectInit(n[0].typ, x.v)
  else:
    let bx = g.genCallOrNode(n[0], n[2], x)
    g.genAssignment(x, bx, n[0].typ, {needToCopy})

proc genAsgn(g: LLGen, n: PNode, fast: bool) =
  if nfPreventCg in n.flags:
    return

  g.cow(n[1])

  if n[0].kind == nkSym and sfGoto in n[0].sym.flags:
    g.config.internalError(n.info, "Goto variables not supported")
  elif optFieldCheck in g.f.options and isDiscriminantField(n[0]):
    var dotExpr = n[0]
    if dotExpr.kind == nkCheckedFieldExpr:
      dotExpr = dotExpr[0]
    let
      obj = dotExpr[0]
      field = dotExpr[1].sym
      objTyp = obj.typ.skipTypes(irrelevantForBackend + tyUserTypeClasses)

    # Only check if not in cast(uncheckedAssign) block
    if g.f.inUncheckedAssignSection == 0:
      let
        objVal = g.genNode(obj, false)
        discFieldTy = g.llStorageType(field.typ)
        unsigned = g.isUnsigned(field.typ)
        tagPath = g.fieldIndex(objTyp, field)
        tagAddr = g.toGEP(objVal.v, tagPath, g.nn("asgn.disc.addr"))
        oldDiscInt = g.buildTruncOrExt(
          g.buildLoad2(discFieldTy, tagAddr, g.nn("asgn.disc.old.val", objVal)),
          g.primitives[tyInt],
          unsigned,
        )

        newDiscVal = g.genNode(n[1], true).v
        newDiscInt = g.buildTruncOrExt(newDiscVal, g.primitives[tyInt], unsigned)

        dt = block:
          let
            sig = hashType(objTyp, g.config)
            typName = g.llName(objTyp, sig)

          g.genDiscTable(objTyp, typName, field, tagPath[^1].n, "")
        lit = g.constNimInt(lengthOrd(g.config, field.typ) + 1)
      discard
        g.callCompilerProc("FieldDiscriminantCheck", [oldDiscInt, newDiscInt, dt, lit])
      message(g.config, n.info, warnCaseTransition)
      discard g.buildStore(field.typ, newDiscVal, tagAddr)
    else:
      # Perform the actual assignment
      let
        ax = g.genNode(n[0], false)
        bx = g.genNode(n[1], true)
        flags =
          if fast:
            {}
          else:
            {needToCopy}

      g.genAssignment(ax, bx, n[0].typ, flags)
  else:
    let
      le = n[0]
      ri = n[1]
    var ax = g.genNode(le, false, prepareMutation = true)
    if ax.lode == nil and ri.kind == nkObjConstr:
      # The object constructor decides between in-place construction and a
      # temporary based on the destination's origin node (bug #26417); path
      # expressions like `x.f` and `x[i]` do not carry their own lode, so the
      # destination would otherwise be mistaken for a fresh location.
      ax.lode = le
    let bx = g.genCallOrNode(le, ri, ax)

    # TODO the cgen uses a fast assignment when assigning the return value
    #      of a call - this code emulates that but we should really mark
    #      the LLValue instead so as to proparely propagate this fact from
    #      calls nested in no-ops etc
    g.genAssignment(
      ax,
      bx,
      le.typ,
      if fast or ri.kind in nkCallKinds:
        {}
      else:
        {needToCopy},
    )

proc genCallMagic(g: LLGen, n: PNode, load: bool, dest: LLValue): LLValue =
  # Some magics have implementations in the std lib that we can use - make sure
  # it's been processed!
  discard g.genFunctionWithBody(n[namePos].sym).v

  g.genCall(nil, n, load, dest)

proc genMagicSlice(g: LLGen, n: PNode, load: bool, formalTyp: PType): LLValue =
  let
    bx = g.genNode(n[2], true).v
    cx = g.genNode(n[3], true).v
    typ = n[1].typ.skipTypes(abstractVar + {tyPtr})
  var v, len: llvm.ValueRef
  case typ.kind
  of tyArray:
    let
      ax = g.genNode(n[1], true)
      # TODO Int128
      first =
        constInt(bx.typeOfX(), g.config.firstOrd(typ).toInt64.culonglong, llvm.True)
      idx = g.b.buildSub(bx, first, g.nn("slice.subb", bx))
      ty = g.llStorageType(typ.elemType)
    if optBoundsCheck in g.f.options:
      let last =
        constInt(bx.typeOfX(), g.config.lastOrd(typ).toInt64.culonglong, llvm.True)

      g.genBoundsCheckArray(ax.v, first, last, bx, cx)
    v = g.b.buildInboundsGEP2(ty, ax, [idx], g.nn("sa", n)).v
  of tyOpenArray, tyVarargs:
    let
      ax = g.buildLoadVar(n[1].typ, g.genNode(n[1], false).v)
      ty = g.llStorageType(typ.elemType)
    if optBoundsCheck in g.f.options:
      let tot = g.buildLoad2(g.intTy, g.buildOpenArrayLenGEP(ax))
      g.genBoundsCheck(ax, tot, bx, cx)

    v = g.buildLoad2(g.ptrTy, g.buildOpenArrayDataGEP(ax))
    v = g.b.buildInboundsGEP2(ty, v, [bx], g.nn("oa", n))
  of tyCString:
    let ax = g.genNode(n[1], true)
    v = g.b.buildInboundsGEP2(g.primitives[tyChar], ax, [bx], g.nn("slice", n)).v
  of tyUncheckedArray:
    let ax = g.genNode(n[1], true)
    v = g.b.buildInboundsGEP2(g.llType(typ), ax, [g.gep0, bx], g.nn("slice", n)).v
  of tyString, tySequence:
    let
      prepareForMutation =
        optSeqDestructors in g.config.globalOptions and typ.kind == tyString and
        (n[1].kind == nkHiddenDeref or formalTyp.skipTypes(abstractInst).kind == tyVar)

      axp = g.genNode(n[1], not prepareForMutation)
      ax =
        if prepareForMutation:
          discard g.callCompilerProc("nimPrepareStrMutationV2", [axp.v])
          g.buildLoadValue(g.llType(n[1].typ), axp)
        else:
          axp
      ty = g.llType(typ)
      seqTy = g.llSeqPayloadType(typ)
      a =
        if n.typ.skipTypes(abstractInst).kind in {tyVar, tyLent}:
          g.buildLoadValue(ty, ax)
        else:
          ax
    if optBoundsCheck in g.f.options:
      let tot = g.loadNimSeqLen(a.v)
      g.genBoundsCheck(a.v, tot, bx, cx)
    v = g.getNimSeqDataPtr(seqTy, a.v, bx)
  else:
    g.config.internalError(n.info, "unknown slice type " & $typ.kind)

  len = g.b.buildSub(cx, bx, g.nn("slice.sub", n))
  len = g.b.buildAdd(len, constInt(len.typeOfX(), 1, llvm.False), g.nn("slice.add", n))

  let tmp = g.localAlloca(g.llOpenArrayType(), g.nn("slice", n))
  discard g.buildStore(v, g.buildOpenArrayDataGEP(tmp))
  discard g.buildStore(len, g.buildOpenArrayLenGEP(tmp))

  LLValue(v: g.maybeLoadValue(g.llOpenArrayType(), tmp, load), lode: n[1])

proc genMagicHigh(g: LLGen, n: PNode): LLValue =
  let len = g.genMagicLength(n).v
  LLValue(v: g.b.buildSub(len, g.constNimInt(1), g.nn("high", len)))

proc genMagicSizeOf(g: LLGen, n: PNode): LLValue =
  let
    t = n[1].typ.skipTypes({tyTypeDesc})
    dl = g.m.getModuleDataLayout()

  LLValue(v: g.constNimInt(dl.aBISizeOfType(g.llType(t)).int))

proc genMagicAlignOf(g: LLGen, n: PNode): LLValue =
  let t = n[1].typ.skipTypes({tyTypeDesc})

  LLValue(v: g.constNimInt(g.getBestAlign(t, g.llType(t))))

proc genMagicOf(g: LLGen, n: PNode): LLValue =
  ## `of` operator - true iff object is not nil and matches type
  var
    ax = g.genNode(n[1], false).v
    nilCheck: llvm.ValueRef
    typ = n[1].typ.skipTypes(abstractInstOwned)

  while typ.kind in {tyVar, tyLent, tyPtr, tyRef}:
    ax = g.buildLoadValue(g.llType(typ), ax)
    if typ.kind notin {tyVar, tyLent}:
      nilCheck = ax
    typ = typ.elementType.skipTypes(typedescInst + {tyOwned})

  let
    destTyp = n[2].typ.skipTypes(typedescPtrs)
    v =
      if nilCheck == nil:
        g.callIsObj(ax, destTyp)
      else:
        g.withNotNilOrNull(nilCheck, g.int1Ty):
          g.callIsObj(ax, destTyp)

  LLValue(v: v)

proc genMagicEcho(g: LLGen, n: PNode) =
  let b = n[1].skipConv

  if b.len == 0:
    let ty = g.ptrTy # g.llStringPayloadType().pointerType().pointerType()
    discard g.callCompilerProc("echoBinSafe", [constNull(ty), g.ni0])
  else:
    let x = g.genNode(b, true).v
    let y = g.constNimInt(b.len)
    discard g.callCompilerProc("echoBinSafe", [x, y])

proc genMagicIncDec(g: LLGen, n: PNode, op: Opcode) =
  let
    ax = g.genNode(n[1], false).v
    bx = g.genNode(n[2], true).v
    t = n[1].typ.skipTypes(
      {tyGenericInst, tyAlias, tySink, tyVar, tyLent, tyRange, tyDistinct}
    )
    a = g.buildLoad2(t, ax)
    b = g.buildTruncOrExt(bx, a.typeOfX(), n[2].typ)

  if optOverflowCheck notin g.f.options or t.kind in {tyUInt .. tyUInt64}:
    let nv = g.b.buildBinOp(op, a, b, g.nn("inc.nv", n))
    discard g.buildStore(nv, ax)
  else:
    let nv = g.callBinOpWithOver(a, b, op, n[1].typ)
    discard g.buildStore(nv, ax)

proc genMagicOrd(g: LLGen, n: PNode): LLValue =
  var ax = g.genNode(n[1], true).v

  if n[1].typ.skipTypes(abstractRange).kind == tyBool:
    # make sure we don't get more bits set than necessary
    ax =
      g.b.buildAnd(ax, ax.typeOfX().constInt(1.cuint, llvm.False), g.nn("ord.bool", n))
  LLValue(v: g.buildTruncOrExt(ax, g.llType(n.typ), n[1].typ))

proc rawGenNew(g: LLGen, dest: LLValue, sizeExpr: llvm.ValueRef, typ: PType) =
  let
    refType = typ.skipTypes(abstractInst)
    bt = refType.elementType
    lbt = g.llType(bt)
    sizeExpr =
      if sizeExpr == nil:
        g.constNimInt(g.getBestSize(bt, lbt))
      else:
        sizeExpr

  assert refType.kind == tyRef

  if optTinyRtti in g.config.globalOptions:
    let
      alignExpr = g.constNimInt(g.getBestAlign(bt, lbt))
      src = g.callCompilerProc("nimNewObj", [sizeExpr, alignExpr])
    g.genRefAssign(dest, src)
  else:
    let ti = g.genTypeInfoV1(typ)
    if dest.storage == OnHeap and usesWriteBarrier(g.config):
      let destl = g.buildLoadValue(g.llType(refType), dest)
      g.withNotNil(destl.v):
        if g.graph.canFormAcycle(typ):
          discard g.callCompilerProc("nimGCunrefRC1", [destl.v], noInvoke = true)
        else:
          discard g.callCompilerProc("nimGCunrefNoCycle", [destl.v], noInvoke = true)
        discard g.buildStore(constNull(g.llType(refType)), dest.v)

      if g.config.selectedGC == gcGo:
        # newObjRC1() would clash with unsureAsgnRef() - which is used by gcGo to
        # implement the write barrier
        let src = g.callCompilerProc("newObj", [ti, sizeExpr])
        g.callUnsureAsgnRef(dest.v, src)
      else:
        # use newObjRC1 as an optimization
        let src = g.callCompilerProc("newObjRC1", [ti, sizeExpr])
        discard g.buildStore(src, dest.v)
    else:
      let src = g.callCompilerProc("newObj", [ti, sizeExpr])
      g.genRefAssign(dest, src)

  g.genObjectInit(bt, g.buildLoad2(g.ptrTy, dest.v)) # lbt.pointerType

proc genMagicNew(g: LLGen, n: PNode) =
  let
    ax = g.genNode(n[1], false)
    sx =
      if n.len == 3:
        g.genNode(n[2], true).v
      else:
        nil

  g.rawGenNew(ax, sx, n[1].typ)

proc genMagicNewFinalize(g: LLGen, n: PNode) =
  if optTinyRtti in g.config.globalOptions:
    let dest = g.genNode(n[1], false)
    g.rawGenNew(dest, nil, n[1].typ)
    return

  let
    dest = g.genNode(n[1], false)
    refType = n[1].typ.skipTypes(abstractVarRange)
    f = g.genNode(n[2], false).v
    ti = g.genTypeInfo(refType)
    bt = refType.elementType.skipTypes(abstractRange)
    lbt = g.llType(bt)
    dl = g.m.getModuleDataLayout()
    sizeOfExpr = g.constNimInt(dl.aBISizeOfType(lbt).int)

  # Funny enough, the finalizer is set for all objects of this type, not
  # just the one that's being created (!)
  let init = ti.getInitializer()
  var newInit = newSeq[llvm.ValueRef](init.getNumOperands())

  for i in 0 ..< newInit.len:
    if i == 6:
      newInit[i] = f
    else:
      newInit[i] = init.getOperand(cuint i)

  ti.setInitializer(constNamedStruct(init.typeOfX(), newInit))

  let src = g.callCompilerProc("newObj", [ti, sizeOfExpr])
  g.genRefAssign(dest, src)
  g.genObjectInit(bt, g.buildLoad2(g.llType(refType), dest.v))

proc genNewSeqAux(g: LLGen, dest: LLValue, destTyp: PType, len: llvm.ValueRef) =
  let
    seqType = destTyp.skipTypes(abstractVarRange)
    ti = g.genTypeInfoV1(seqType)
    args = [ti, len]

  if dest.storage == OnHeap and usesWriteBarrier(g.config):
    let destl = g.buildLoadValue(g.llType(destTyp), dest)
    g.withNotNil(destl.v):
      if g.graph.canFormAcycle(destTyp):
        discard g.callCompilerProc("nimGCunrefRC1", [destl.v], noInvoke = true)
      else:
        discard g.callCompilerProc("nimGCunrefNoCycle", [destl.v], noInvoke = true)
      discard g.buildStore(constNull(g.llType(destTyp)), dest.v)

    if not len.isZero():
      if g.config.selectedGC == gcGo:
        # we need the write barrier
        let src = g.callCompilerProc("newSeq", args)
        g.callUnsureAsgnRef(dest.v, src)
      else:
        let src = g.callCompilerProc("newSeqRC1", args)
        discard g.buildStore(src, dest.v)
  else:
    assert optSeqDestructors notin g.config.globalOptions
    let src =
      if len.isZero():
        g.llType(seqType).constNull()
      else:
        g.callCompilerProc("newSeq", args)
    g.genRefAssign(dest, src)

proc makePtrType(baseType: PType, idgen: IdGenerator): PType =
  result = newType(tyPtr, idgen, baseType.owner)
  addSonSkipIntLit(result, baseType, idgen)

proc makeAddr(n: PNode, idgen: IdGenerator): PNode =
  if n.kind == nkHiddenAddr:
    result = n
  else:
    result = newTree(nkHiddenAddr, n)
    result.typ = makePtrType(n.typ, idgen)

proc genMagicNewSeq(g: LLGen, n: PNode) =
  if optSeqDestructors in g.config.globalOptions:
    # cgen _actually_ modifies the ast :facepalm:
    n[1] = makeAddr(n[1], g.idgen)
    discard g.genCall(nil, n, false, LLValue())
  else:
    let
      ax = g.genNode(n[1], false)
      bx = g.genNode(n[2], true).v

    g.genNewSeqAux(ax, n[1].typ, bx)

proc genMagicNewSeqOfCap(g: LLGen, n: PNode): LLValue =
  let
    seqtype = n.typ.skipTypes(abstractVarRange)
    ax = g.genNode(n[1], true).v
    v =
      if optSeqDestructors in g.config.globalOptions:
        let
          tmp = g.localAlloca(seqtype, g.nn("nsoc", n))
          elemTy = g.llStorageType(seqtype.elemType)
          dl = g.m.getModuleDataLayout()
          ty = g.llType(seqtype)

          s = g.callCompilerProc(
            "newSeqPayloadUninit",
            [
              ax,
              g.constNimInt(int dl.aBISizeOfType(elemTy)),
              g.constNimInt(g.getBestAlign(seqtype.elemType, elemTy)),
            ],
          )
        discard g.buildStore(g.constNimInt(0), tmp) # length
        discard g.buildStore(
          s, g.b.buildInboundsGEP2(ty, tmp, [g.gep0, g.gep1], g.nn("payload", n))
        )
        g.buildLoad2(ty, tmp)
      else:
        let ti = g.genTypeInfoV1(seqtype)
        g.callCompilerProc("nimNewSeqOfCap", [ti, ax])

  LLValue(v: v, storage: OnHeap)

proc genMagicLengthOpenArray(g: LLGen, n: PNode): LLValue =
  let ax = g.buildLoadVar(n[1].typ, g.genNode(n[1], false).v)
  LLValue(v: g.buildLoad2(g.intTy, g.buildOpenArrayLenGEP(ax)))

proc genMagicLengthStr(g: LLGen, n: PNode): LLValue =
  let
    v = g.genNode(n[1], true).v
    pre = g.b.getInsertBlock()
    lload = g.b.appendBasicBlockInContext(g.lc, g.nn("str.len.load", n))
    ldone = g.b.appendBasicBlockInContext(g.lc, g.nn("str.len.done", n))

  # nil check
  let cond =
    g.b.buildICmp(llvm.IntEQ, v, v.typeOfX().constNull(), g.nn("str.len.isnil", n))

  discard g.b.buildCondBr(cond, ldone, lload)

  # load length if v is not nil
  g.b.positionBuilderAtEnd(lload)
  let
    fty = llvm.functionType(g.csizetTy, [g.primitives[tyCString]])
    f = g.m.getOrInsertFunction("strlen", fty)

  f.addFuncAttribute(g.attrNoUnwind)

  let v1 = g.buildTruncOrExt(
    g.buildCall2(fty, f, [v], g.nn("str.len.call", n)), g.primitives[tyInt], false
  )
  discard g.b.buildBr(ldone)

  g.b.positionBuilderAtEnd(ldone)

  # 0 from pre block or loaded length
  let phi = g.b.buildPHI(g.primitives[tyInt], g.nn("str.len", n))

  let v0 = g.ni0
  phi.addIncoming([v0, v1], [pre, lload])

  LLValue(v: phi)

proc genMagicLengthSeq(g: LLGen, n: PNode): LLValue =
  let v = g.genNode(n[1], true).v

  LLValue(v: g.loadNimSeqLen(v))

proc genMagicLength(g: LLGen, n: PNode): LLValue =
  let typ = skipTypes(n[1].typ, abstractVar + tyUserTypeClasses)
  case typ.kind
  of tyOpenArray, tyVarargs:
    g.genMagicLengthOpenArray(n)
  of tyCString:
    g.genMagicLengthStr(n)
  of tySequence, tyString:
    g.genMagicLengthSeq(n)
  of tyArray:
    LLValue(v: g.constNimInt(g.config.lengthOrd(typ)))
  else:
    g.config.internalError(n.info, "genMagicLength " & $n[1].typ)
    LLValue()

proc genMagicIncl(g: LLGen, n: PNode) =
  let
    ax = g.genNode(n[1], false).v
    bx = g.genNode(n[2], true).v
    typ = skipTypes(n[1].typ, abstractVar)
    size = g.config.getSize(typ)
    ty = g.llType(typ)

  if size <= 8:
    let
      mask = g.buildSetMask(ty, g.setElemIndex(typ, bx), size)
      a = g.buildLoad2(ty, ax)
      res = g.b.buildOr(a, mask, g.nn("masked", a))
    discard g.buildStore(res, ax)
  else:
    let
      (gep, mask) = g.buildSetGEPMask(ty, ax, g.setElemIndex(typ, bx))
      a = g.buildLoad2(ty.getElementType(), gep)
      res = g.b.buildOr(a, mask, g.nn("masked", a))
    discard g.buildStore(res, gep)

proc genMagicExcl(g: LLGen, n: PNode) =
  let
    ax = g.genNode(n[1], false).v
    bx = g.genNode(n[2], true).v
    typ = skipTypes(n[1].typ, abstractVar)
    size = g.config.getSize(typ)
    ty = g.llType(typ)

  if size <= 8:
    let
      mask = g.buildSetMask(ty, g.setElemIndex(typ, bx), size)
      a = g.buildLoad2(ty, ax)
      res = g.b.buildAnd(a, g.buildBitnot(mask), g.nn("masked", a))
    discard g.buildStore(res, ax)
  else:
    let
      (gep, mask) = g.buildSetGEPMask(ty, ax, g.setElemIndex(typ, bx))
      a = g.buildLoad2(ty.getElementType(), gep)
      res = g.b.buildAnd(a, g.buildBitnot(mask), g.nn("masked", a))
    discard g.buildStore(res, gep)

proc genMagicCard(g: LLGen, n: PNode): LLValue =
  let
    typ = skipTypes(n[1].typ, abstractVar)
    size = g.config.getSize(typ)
    ty = g.llType(typ)
    cardTy = g.llType(n.typ)

  if size <= 8:
    let
      ax = g.genNode(n[1], true).v
      ctp = g.callCtpop(ax, size)
    LLValue(v: g.buildTruncOrExt(ctp, cardTy, true))
  else:
    let
      ax = g.genNode(n[1], false).v
      size = g.constNimInt(size.int)
      tot = g.localAlloca(n.typ, g.nn("card.tot", n), init = true)
    g.withLoop(size, "card"):
      let
        ai = g.buildLoad2(
          ty.getElementType(),
          g.b.buildInboundsGEP2(ty.getElementType(), ax, [i], g.nn("card.i", i)),
        )
        a = g.callCtpop(ai, 1)
        b = g.buildLoad2(cardTy, tot)
        c =
          g.b.buildAdd(g.buildTruncOrExt(a, b.typeOfX(), true), b, g.nn("card.add", n))
      discard g.buildStore(c, tot)

    LLValue(v: g.buildLoad2(cardTy, tot))

proc genMagicChr(g: LLGen, n: PNode): LLValue =
  let ax = g.genNode(n[1], true).v

  let t = g.llType(n.typ)
  LLValue(
    v:
      if t != ax.typeOfX():
        g.b.buildTrunc(ax, t, g.nn("chr.t", n))
      else:
        ax
  )

proc genMagicGCref(g: LLGen, n: PNode) =
  let ax = g.genNode(n[1], true).v
  g.withNotNil(ax):
    discard g.callCompilerProc("nimGCref", [ax])

proc genMagicGCunref(g: LLGen, n: PNode) =
  let ax = g.genNode(n[1], true).v
  g.withNotNil(ax):
    discard g.callCompilerProc("nimGCunref", [ax])

proc normaliseBinOpOperands(g: LLGen, n: PNode, ax, bx: var llvm.ValueRef) =
  # Bool operands arrive in storage form (i8) or value form (i1);
  # normalise to i1 before the arithmetic. Then widen the narrower
  # operand to match the wider one. This seems to happen with unsigned
  # ints for example, see https://github.com/nim-lang/Nim/issues/4176
  if isBoolType(n.typ):
    ax = g.toBoolVal(ax, n.typ)
    bx = g.toBoolVal(bx, n.typ)
  if ax.typeOfX().getTypeKind() == llvm.IntegerTypeKind and
      bx.typeOfX().getTypeKind() == llvm.IntegerTypeKind and
      ax.typeOfX().getIntTypeWidth() != bx.typeOfX().getIntTypeWidth():
    if ax.typeOfX().getIntTypeWidth() > bx.typeOfX().getIntTypeWidth():
      bx = g.buildTruncOrExt(bx, ax.typeOfX(), g.isUnsigned(n[2].typ))
    else:
      ax = g.buildTruncOrExt(ax, bx.typeOfX(), g.isUnsigned(n[1].typ))

proc genMagicBinOp(g: LLGen, n: PNode, op: Opcode): LLValue =
  var
    ax = g.genNode(n[1], true).v
    bx = g.genNode(n[2], true).v

  g.normaliseBinOpOperands(n, ax, bx)

  let bo = g.b.buildBinOp(op, ax, bx, g.nn("binop." & $op, n))
  # Operands were widened to a common width, which normally is the
  # result width; truncate only if the result type is narrower.
  LLValue(v: g.buildTruncOrExt(bo, g.llType(n.typ), n.typ))

proc genMagicBinOpMask(g: LLGen, n: PNode, op: Opcode): LLValue =
  var
    ax = g.genNode(n[1], true).v
    bx = g.genNode(n[2], true).v

  g.normaliseBinOpOperands(n, ax, bx)

  let
    mask = n.typ.size * 8 - 1
    bm = g.b.buildBinOp(
      Opcode.And,
      bx,
      constInt(bx.typeOfX, mask.culonglong, llvm.False),
      g.nn("binop.mask", n),
    )
    bo = g.b.buildBinOp(op, ax, bm, g.nn("binop." & $op, n))
  # Shifts: the shift amount is usually wider (int) than the
  # result type, so this truncates bo back to llType(n.typ).
  LLValue(v: g.buildTruncOrExt(bo, g.llType(n.typ), n.typ))

proc genMagicBinOpOverflow(g: LLGen, n: PNode, op: Opcode): LLValue =
  if optOverflowCheck notin g.f.options:
    return g.genMagicBinOp(n, op)

  var
    ax = g.genNode(n[1], true).v
    bx = g.genNode(n[2], true).v

  g.normaliseBinOpOperands(n, ax, bx)

  let bo = g.callBinOpWithOver(ax, bx, op, n.typ)
  LLValue(v: g.buildTruncOrExt(bo, g.llType(n.typ), n.typ))

proc genMagicBinOpF(g: LLGen, n: PNode, op: Opcode, unsigned = false): LLValue =
  let
    ax = g.genNode(n[1], true).v
    bx = g.genNode(n[2], true).v

  let v = g.b.buildBinOp(op, ax, bx, g.nn("binop." & $op, n))

  if optNaNCheck in g.f.options:
    let isnan = g.b.buildFCmp(llvm.RealUNO, v, v, g.nn("isnan", n))
    g.callRaise(isnan, "raiseFloatInvalidOp")
  if optInfCheck in g.f.options:
    # same as cgen: v != 0.0 and (v * 0.5 == v)
    let
      notZero = g.b.buildFCmp(
        llvm.RealUNE, v, constReal(v.typeOfX(), cdouble(0)), g.nn("iszero", n)
      )
      half = g.b.buildFMul(v, constReal(v.typeOfX(), cdouble(0.5)), g.nn("half", n))
      isEq = g.b.buildFCmp(llvm.RealOEQ, v, half, g.nn("iseq", n))
      isinf = g.b.buildBinOp(llvm.And, notZero, isEq, g.nn("isinf", n))
      v64 = g.b.buildFPExt(v, g.primitives[tyFloat64], g.nn("fpext", v))
    g.callRaise(isinf, "raiseFloatOverflow", [v64])

  LLValue(v: v)

proc genMagicMinMaxI(g: LLGen, n: PNode, op: IntPredicate): LLValue =
  let
    ax = g.genNode(n[1], true).v
    bx = g.genNode(n[2], true).v
    cmp = g.b.buildICmp(op, ax, bx, g.nn($op & ".cmp", n))

  LLValue(v: g.b.buildSelect(cmp, ax, bx, g.nn($op, n)))

proc genMagicCmpI(g: LLGen, n: PNode, op: IntPredicate): LLValue =
  var
    ax = g.genNode(n[1], true).v
    bx = g.genNode(n[2], true).v
    aTy = ax.typeOfX()
    bTy = bx.typeOfX()

  if aTy.getTypeKind() == llvm.IntegerTypeKind and
      bTy.getTypeKind() == llvm.IntegerTypeKind:
    let iTy = if aTy.getIntTypeWidth() > bTy.getIntTypeWidth(): aTy else: bTy

    ax = g.buildTruncOrExt(ax, iTy, g.isUnsigned(n[1].typ))
    bx = g.buildTruncOrExt(bx, iTy, g.isUnsigned(n[2].typ))

  # unsigned doesn't matter here - we've already normalized ints
  LLValue(
    v: g.b.buildICmp(
      op,
      g.preCast(false, ax, n[1].typ),
      g.preCast(false, bx, n[2].typ),
      g.nn("icmp." & $op, n),
    )
  )

proc genMagicCmpF(g: LLGen, n: PNode, op: RealPredicate): LLValue =
  let
    ax = g.genNode(n[1], true).v
    bx = g.genNode(n[2], true).v

  LLValue(v: g.b.buildFCmp(op, ax, bx, g.nn($op, n)))

proc genMagicEqCString(g: LLGen, n: PNode, load: bool, dest: LLValue): LLValue =
  g.genCallMagic(n, load, dest) # Implemented in std lib

proc genMagicEqProc(g: LLGen, n: PNode): LLValue =
  let v =
    if n[1].typ.skipTypes(abstractInst).callConv == ccClosure:
      let
        ax = g.genNode(n[1], false).v
        bx = g.genNode(n[2], false).v
        a0 = g.buildClosurePrcGEP(ax)
        a1 = g.buildClosureEnvGEP(ax)
        b0 = g.buildClosurePrcGEP(bx)
        b1 = g.buildClosureEnvGEP(bx)

      let x0 = g.b.buildICmp(
        llvm.IntEQ,
        g.buildLoad2(g.ptrTy, a0),
        g.buildLoad2(g.ptrTy, b0),
        g.nn("eq.prc.0", n),
      )
      let x1 = g.b.buildICmp(
        llvm.IntEQ,
        g.buildLoad2(g.ptrTy, a1),
        g.buildLoad2(g.ptrTy, b1),
        g.nn("eq.prc.1", n),
      )

      g.b.buildAnd(x0, x1, g.nn("eq.prc", n))
    else:
      let
        ax = g.genNode(n[1], true).v
        bx = g.genNode(n[2], true).v

      g.b.buildICmp(llvm.IntEQ, ax, bx, g.nn("eq.prc", n))
  LLValue(v: v)

proc genMagicUnaryMinus(g: LLGen, n: PNode): LLValue =
  let
    ax = g.genNode(n[1], true).v
    bx = ax.typeOfX().constNull()

  LLValue(
    v:
      if optOverflowCheck in g.f.options:
        g.callBinOpWithOver(bx, ax, llvm.Sub, n.typ)
      else:
        g.b.buildSub(bx, ax, g.nn("neg", ax))
  )

proc genMagicAbsI(g: LLGen, n: PNode): LLValue =
  let
    ax = g.genNode(n[1], true).v
    bx = ax.typeOfX().constNull()

  let
    pre = g.b.getInsertBlock()
    linv = g.b.appendBasicBlockInContext(g.lc, g.nn("abs.inv", n))
    ldone = g.b.appendBasicBlockInContext(g.lc, g.nn("abs.done", n))

  # >=0 check
  let cmp = g.b.buildICmp(llvm.IntSGE, ax, bx, g.nn("abs.sge", n))

  discard g.b.buildCondBr(cmp, ldone, linv)

  # load length if v is not nil
  g.b.positionBuilderAtEnd(linv)

  let
    v1 =
      if optOverflowCheck in g.f.options:
        g.callBinOpWithOver(bx, ax, llvm.Sub, n.typ)
      else:
        g.b.buildSub(bx, ax, g.nn("abs.neg", n))
    v1src = g.b.getInsertBlock() # callBinOpWithOver will change insert block

  discard g.b.buildBr(ldone)

  g.b.positionBuilderAtEnd(ldone)

  # 0 from pre block or loaded length
  let phi = g.b.buildPHI(ax.typeOfX(), g.nn("abs", n))

  phi.addIncoming([ax, v1], [pre, v1src])

  LLValue(v: phi)

proc genMagicNot(g: LLGen, n: PNode): LLValue =
  let ax = g.genNode(n[1], true).v
  LLValue(v: g.buildNot(ax))

proc genMagicBitnot(g: LLGen, n: PNode): LLValue =
  let ax = g.genNode(n[1], true).v
  LLValue(v: g.buildBitnot(ax))

proc genMagicUnaryMinusF64(g: LLGen, n: PNode): LLValue =
  let ax = g.genNode(n[1], true).v
  LLValue(v: g.b.buildFNeg(ax, g.nn("fneg", ax)))

proc genMagicToStr(g: LLGen, n: PNode, f: string): LLValue =
  let a = g.genNode(n[1], true).v
  LLValue(v: g.callCompilerProc(f, [a]))

proc genMagicStrToStr(g: LLGen, n: PNode): LLValue =
  g.genNode(n[1], true)

proc genEnumToStr(g: LLGen, n: PNode): LLValue =
  let t = n[1].typ.skipTypes(abstractInst + {tyRange})
  let toStrProc = getToStringProc(g.module.g.graph, t)
  # XXX need to modify this logic for IC.
  var n = copyTree(n)
  n[0] = newSymNode(toStrProc)
  g.genNode(n, true)

proc genMagicEnumToStr(g: LLGen, n: PNode): LLValue =
  if optTinyRtti in g.config.globalOptions:
    g.genEnumToStr(n)
  else:
    let
      ax = g.genNode(n[1], true).v
      typ = skipTypes(n[1].typ, abstractVarRange)
    LLValue(
      v: g.callCompilerProc(
        "reprEnum",
        [g.buildTruncOrExt(ax, g.primitives[tyInt], typ), g.genTypeInfoV1(typ)],
      )
    )

proc genMagicAndOr(g: LLGen, n: PNode): LLValue =
  let ax = g.genNode(n[1], true).v

  # Narrow the left operand once, before branching, while still in `pre`;
  # the same i1 feeds both the branch and the PHI.
  let axv = g.toBoolVal(ax, n.typ)

  let
    pre = g.b.getInsertBlock()
    aonext = g.b.appendBasicBlockInContext(g.lc, g.nn("andor.next", n))
    aoend = g.b.appendBasicBlockInContext(g.lc, g.nn("andor.end", n))

  if n[0].sym.magic == mAnd:
    discard g.b.buildCondBr(axv, aonext, aoend)
  else:
    discard g.b.buildCondBr(axv, aoend, aonext)

  g.b.positionBuilderAtEnd(aonext)

  let bx = g.genNode(n[2], true).v
  # Narrow the right operand here, in `bend`, the block that feeds the PHI
  let bxv = g.toBoolVal(bx, n.typ)
  let bend = g.b.getInsertBlock()
  discard g.b.buildBr(aoend)

  g.b.positionAndMoveToEnd(aoend)

  let phi = g.b.buildPHI(g.int1Ty, g.nn("and.res", n))

  phi.addIncoming([axv, bxv], [pre, bend])

  LLValue(v: phi)

proc genMagicEqStr(g: LLGen, n: PNode): LLValue =
  let
    ax = g.genNode(n[1], true).v
    bx = g.genNode(n[2], true).v

  LLValue(v: g.callCompilerProc("eqStrings", [ax, bx]))

proc genMagicLeStr(g: LLGen, n: PNode): LLValue =
  let
    ax = g.genNode(n[1], true).v
    bx = g.genNode(n[2], true).v
    cmp = g.callCompilerProc("cmpStrings", [ax, bx])

  LLValue(v: g.b.buildICmp(llvm.IntSLE, cmp, g.ni0, g.nn("le.str", n)))

proc genMagicLtStr(g: LLGen, n: PNode): LLValue =
  let
    ax = g.genNode(n[1], true).v
    bx = g.genNode(n[2], true).v
    cmp = g.callCompilerProc("cmpStrings", [ax, bx])

  LLValue(v: g.b.buildICmp(llvm.IntSLT, cmp, g.ni0, g.nn("lt.str", n)))

proc genMagicSetCmp(g: LLGen, strict: bool, n: PNode): LLValue =
  let
    ax = g.genNode(n[1], true).v
    bx = g.genNode(n[2], true).v
    typ = skipTypes(n[1].typ, abstractVar)
    size = g.config.getSize(typ)

  if size <= 8:
    let
      b = g.buildBitnot(bx)
      ab = g.b.buildAnd(ax, b, g.nn("setcmp.ab"))
      le = g.b.buildICmp(llvm.IntEQ, ab, ab.typeOfX().constNull(), g.nn("setcmp.le", n))
      v =
        if strict:
          let ne = g.b.buildICmp(llvm.IntNE, ax, bx, g.nn("setcmp.ne", n))
          g.b.buildAnd(le, ne, g.nn("setcmp.res", n))
        else:
          le
    LLValue(v: v)
  else:
    let o = g.localAlloca(g.int1Ty, g.nn("setcmp.o", n))
    discard g.buildStore(g.constInt1(true), o)

    # loop! init idx
    let i = g.localAlloca(g.primitives[tyInt], g.nn("set.i", n))
    discard g.buildStore(g.ni0, i)

    let
      rcmp = g.b.appendBasicBlockInContext(g.lc, g.nn("setcmp.cmp", n))
      rloop = g.b.appendBasicBlockInContext(g.lc, g.nn("setcmp.loop", n))
      rinc = g.b.appendBasicBlockInContext(g.lc, g.nn("setcmp.inc", n))
      rfalse = g.b.appendBasicBlockInContext(g.lc, g.nn("setcmp.false", n))
      rdone = g.b.appendBasicBlockInContext(g.lc, g.nn("setcmp.done", n))

    # jump to comparison
    discard g.b.buildBr(rcmp)

    # check idx
    g.b.positionBuilderAtEnd(rcmp)
    let il = g.buildLoad2(i.getAllocatedType(), i)
    let cond =
      g.b.buildICmp(llvm.IntSLT, il, g.constNimInt(size.int), g.nn("setcmp.isdone", n))
    discard g.b.buildCondBr(cond, rloop, rdone)

    # loop body
    g.b.positionBuilderAtEnd(rloop)

    let
      ty = g.primitives[tyUInt8]
      al = g.buildLoad2(ty, g.b.buildInboundsGEP2(ty, ax, [il], g.nn("setcmp.al", n)))
      bl = g.buildLoad2(ty, g.b.buildInboundsGEP2(ty, bx, [il], g.nn("setcmp.bl", n)))
      b = g.buildBitnot(bl)

    var cont: llvm.ValueRef
    let
      ab = g.b.buildAnd(al, b, g.nn("setcmp.ab", n))
      le = g.b.buildICmp(llvm.IntEQ, ab, ab.typeOfX().constNull(), g.nn("setcmp.eq", n))
    if strict:
      let ne = g.b.buildICmp(llvm.IntNE, ax, bx, g.nn("setcmp.ne"))
      cont = g.b.buildAnd(le, ne, g.nn("setcmp.cont", n))
    else:
      cont = le

    discard g.b.buildCondBr(cont, rinc, rfalse)

    g.b.positionBuilderAtEnd(rinc)

    # inc idx
    let next =
      g.b.buildAdd(il, constInt(il.typeOfX(), 1, llvm.False), g.nn("setcmp.inc", n))
    discard g.buildStore(next, i)
    # back to comparison
    discard g.b.buildBr(rcmp)

    g.b.positionBuilderAtEnd(rfalse)
    discard g.buildStore(g.constInt1(false), o)
    discard g.b.buildBr(rdone)

    # continue at the end
    g.b.positionBuilderAtEnd(rdone)

    LLValue(v: g.buildLoad2(g.int1Ty, o))

proc genMagicEqSet(g: LLGen, n: PNode): LLValue =
  let
    ax = g.genNode(n[1], true).v
    bx = g.genNode(n[2], true).v
    typ = skipTypes(n[1].typ, abstractVar)
    size = g.config.getSize(typ)

  if size <= 8:
    LLValue(v: g.b.buildICmp(llvm.IntEQ, ax, bx, g.nn("seteq.eq", n)))
  else:
    # loop! init idx
    let i = g.localAlloca(g.primitives[tyInt], g.nn("seteq.i", n))
    discard g.buildStore(g.ni0, i)

    let
      rcmp = g.b.appendBasicBlockInContext(g.lc, g.nn("seteq.cmp", n))
      rloop = g.b.appendBasicBlockInContext(g.lc, g.nn("seteq.loop", n))
      rne = g.b.appendBasicBlockInContext(g.lc, g.nn("seteq.ne", n))
      rinc = g.b.appendBasicBlockInContext(g.lc, g.nn("seteq.inc", n))
      rdone = g.b.appendBasicBlockInContext(g.lc, g.nn("seteq.done", n))

    # jump to comparison
    discard g.b.buildBr(rcmp)

    # check idx
    g.b.positionBuilderAtEnd(rcmp)
    let il = g.buildLoad2(i.getAllocatedType(), i)
    let cond =
      g.b.buildICmp(llvm.IntSLT, il, g.constNimInt(size.int), g.nn("seteq.cond", n))
    discard g.b.buildCondBr(cond, rloop, rdone)

    # loop body
    g.b.positionBuilderAtEnd(rloop)

    let
      ty = g.primitives[tyUInt8]
      a = g.buildLoad2(ty, g.b.buildInboundsGEP2(ty, ax, [il], g.nn("seteq.a", n)))
      b = g.buildLoad2(ty, g.b.buildInboundsGEP2(ty, bx, [il], g.nn("seteq.b", n)))
      cmp = g.b.buildICmp(llvm.IntEQ, a, b, g.nn("seteq.cmp", n))
    discard g.b.buildCondBr(cmp, rinc, rne)
    g.b.positionBuilderAtEnd(rne)

    discard g.b.buildBr(rdone)

    # inc idx
    g.b.positionBuilderAtEnd(rinc)
    let next =
      g.b.buildAdd(il, constInt(il.typeOfX(), 1, llvm.False), g.nn("set.inc", n))
    discard g.buildStore(next, i)
    # back to comparison
    discard g.b.buildBr(rcmp)

    # continue at the end
    g.b.positionBuilderAtEnd(rdone)

    let phi = g.b.buildPHI(g.int1Ty, g.nn("set.eq", n))
    phi.addIncoming([g.constInt1(false), g.constInt1(true)], [rne, rcmp])
    LLValue(v: phi)

proc genMagicSetBinOp(g: LLGen, op: llvm.Opcode, invert: bool, n: PNode): LLValue =
  let
    ax = g.genNode(n[1], true).v
    bx = g.genNode(n[2], true).v
    typ = skipTypes(n[1].typ, abstractVar)

  let size = g.config.getSize(typ)
  if size <= 8:
    let
      a = ax
      b = bx
    let s =
      if invert:
        g.buildBitnot(b)
      else:
        b
    LLValue(v: g.b.buildBinOp(op, a, s, g.nn("setbo.res")))
  else:
    let tmp = g.localAlloca(typ, g.nn("setbo.tmp", n))

    # loop! init idx
    let i = g.localAlloca(g.primitives[tyInt], g.nn("setbo.i", n))
    discard g.buildStore(g.ni0, i)

    let
      rcmp = g.b.appendBasicBlockInContext(g.lc, g.nn("setbo.cmp", n))
      rloop = g.b.appendBasicBlockInContext(g.lc, g.nn("setbo.loop", n))
      rdone = g.b.appendBasicBlockInContext(g.lc, g.nn("setbo.done", n))

    # jump to comparison
    discard g.b.buildBr(rcmp)

    # check idx
    g.b.positionBuilderAtEnd(rcmp)
    let il = g.buildLoad2(i.getAllocatedType(), i)
    let cond =
      g.b.buildICmp(llvm.IntSLT, il, g.constNimInt(size.int), g.nn("setbo.cond", n))
    discard g.b.buildCondBr(cond, rloop, rdone)

    # loop body
    g.b.positionBuilderAtEnd(rloop)

    let
      ty = g.primitives[tyUInt8]
      a = g.buildLoad2(ty, g.b.buildInboundsGEP2(ty, ax, [il], g.nn("setbo.al", n)))
      b = g.buildLoad2(ty, g.b.buildInboundsGEP2(ty, bx, [il], g.nn("setbo.bl", n)))
      s =
        if invert:
          g.buildBitnot(b)
        else:
          b
      o = g.b.buildBinOp(op, a, s, g.nn("setbo.op", n))
      p = g.b.buildInboundsGEP2(
        tmp.getAllocatedType(), tmp, [g.gep0, il], g.nn("setbo.p", n)
      )

    discard g.buildStore(o, p)

    # inc idx
    let next =
      g.b.buildAdd(il, constInt(il.typeOfX(), 1, llvm.False), g.nn("setbo.next", n))
    discard g.buildStore(next, i)
    # back to comparison
    discard g.b.buildBr(rcmp)

    # continue at the end
    g.b.positionBuilderAtEnd(rdone)

    LLValue(v: g.buildLoadValue(tmp.getAllocatedType(), tmp))

proc genMagicConStrStr(g: LLGen, n: PNode): LLValue =
  var tgtlen = g.ni0

  var constlen = 0
  var exprs: seq[llvm.ValueRef] = @[]

  for s in n.sons[1 ..< n.len]:
    let sx = g.genNode(s, true).v
    exprs.add(sx)

    if skipTypes(s.typ, abstractVarRange).kind == tyChar:
      inc(constlen)
    elif s.kind in {nkStrLit .. nkTripleStrLit}:
      inc(constlen, len(s.strVal))
    else:
      let slen = g.loadNimSeqLen(sx)
      tgtlen = g.b.buildAdd(tgtlen, slen, g.nn("constrstr.tgtlen", n))

  if constlen > 0:
    tgtlen = g.b.buildAdd(tgtlen, g.constNimInt(constlen), g.nn("constrstr.tgtlen", n))

  # Allocate result
  let
    tgt = g.callCompilerProc("rawNewString", [tgtlen])
    arg =
      if optSeqDestructors in g.config.globalOptions:
        let tmp = g.localAlloca(tgt.typeOfX(), g.nn("tmp", n))
        discard g.buildStore(tgt, tmp)
        tmp
      else:
        tgt

  # Copy data
  for i in 1 ..< n.len:
    let
      sx = exprs[i - 1]
      s = n[i]

    if skipTypes(s.typ, abstractVarRange).kind == tyChar:
      discard g.callCompilerProc("appendChar", [arg, sx])
    else:
      discard g.callCompilerProc("appendString", [arg, sx])

  let res =
    if optSeqDestructors in g.config.globalOptions:
      g.buildLoad2(tgt.typeOfX(), arg)
    else:
      arg

  LLValue(v: res, lode: n, storage: OnHeap)

proc genMagicDotDot(g: LLGen, n: PNode, load: bool, dest: LLValue): LLValue =
  g.genCallMagic(n, load, dest) # Implemented in std lib

proc genMagicAppendStrCh(g: LLGen, n: PNode) =
  let
    ax = g.genNode(n[1], false)
    bx = g.genNode(n[2], true).v

  if optSeqDestructors in g.config.globalOptions:
    discard g.callCompilerProc("nimAddCharV1", [ax.v, bx])
  else:
    let
      a = g.buildLoadValue(g.llType(n[1].typ), ax)
      ret = g.callCompilerProc("addChar", [a.v, bx])

    g.genRefAssign(ax, ret)

proc genMagicAppendStrStr(g: LLGen, n: PNode) =
  let
    tgtp = g.genNode(n[1], false)
    tgt = g.buildLoad2(g.llType(n[1].typ), tgtp.v)

  # First, find out total length of the new strings
  var tgtlen = g.ni0

  var constlen = 0
  var exprs: seq[llvm.ValueRef] = @[]
  for i in 2 ..< n.len:
    let s = n[i]
    let sx = g.genNode(s, true).v
    exprs.add(sx)

    if skipTypes(s.typ, abstractVarRange).kind == tyChar:
      inc(constlen)
    elif s.kind in {nkStrLit .. nkTripleStrLit}:
      inc(constlen, len(s.strVal))
    else:
      let slen = g.loadNimSeqLen(sx)
      tgtlen = g.b.buildAdd(tgtlen, slen, g.nn("str.adds.tot." & $i, n))

  if constlen > 0:
    tgtlen =
      g.b.buildAdd(tgtlen, g.constNimInt(constlen), g.nn("str.adds.tot.const", n))

  # Make room
  let dest =
    if optSeqDestructors in g.config.globalOptions:
      discard g.callCompilerProc("prepareAdd", [tgtp.v, tgtlen])
      tgtp.v
    else:
      let newstr = g.callCompilerProc("resizeString", [tgt, tgtlen])
      g.genRefAssign(tgtp, newstr)
      newstr

  # Copy data
  for i in 2 ..< n.len:
    let sx = exprs[i - 2]

    let s = n[i]
    if skipTypes(s.typ, abstractVarRange).kind == tyChar:
      discard g.callCompilerProc("appendChar", [dest, sx])
    else:
      discard g.callCompilerProc("appendString", [dest, sx])

proc genMagicAppendSeqElem(g: LLGen, n: PNode) =
  if optSeqDestructors in g.config.globalOptions:
    n[1] = makeAddr(n[1], g.idgen)
    discard g.genCall(nil, n, false, LLValue())
    return

  let
    ax = g.genNode(n[1], false)
    seqTyp = n[1].typ.skipTypes({tyVar, tyLent})
    ty = g.llType(seqTyp)
    seqTy = g.llSeqPayloadType(seqTyp)
    # Evaluate n[2] before calling incrSeqV3 as it will reset the length of the
    # old instance when it grows!
    bx = g.genNode(n[2], g.loadAssignment(seqTyp.elemType))
    a = g.buildLoad2(ty, ax.v)
    newseq = g.callCompilerProc("incrSeqV3", [a, g.genTypeInfoV1(seqTyp)])
    tgt = LLValue(v: newseq, storage: OnHeap)
    lenp = g.buildNimSeqLenGEP(tgt.v) # guaranteed not nil!
    len = g.buildLoad2(g.primitives[tyInt], lenp)

  g.genRefAssign(ax, tgt.v)

  let newlen = g.b.buildAdd(len, g.constNimInt(1), g.nn("seq.add.newlen", n))
  discard g.buildStore(newlen, lenp)

  g.genAssignment(
    g.buildNimSeqDataGEP(seqTy, tgt, len), bx, seqTyp.elemType, {needToCopy}
  )

# Here, we need to emulate the C compiler and generate comparisons instead of
# sets, else we'll have crashes when out-of-range ints are compared against
# curlies

# from C compiler
proc fewCmps(g: LLGen, s: PNode): bool =
  # this function estimates whether it is better to emit code
  # for constructing the set or generating a bunch of comparisons directly
  if s.kind != nkCurly:
    g.config.internalError(s.info, "fewCmps")
  if (g.config.getSize(s.typ) <= g.config.target.intSize) and (nfAllConst in s.flags):
    false # it is better to emit the set generation code
  elif elemType(s.typ).kind in {tyInt, tyInt16 .. tyInt64}:
    true # better not emit the set if int is basetype!
  else:
    s.len <= 8 # 8 seems to be a good value

proc genMagicInSet(g: LLGen, n: PNode): LLValue =
  if (n[1].kind == nkCurly) and g.fewCmps(n[1]):
    let s =
      if n[2].kind in {nkChckRange, nkChckRange64}:
        n[2][0]
      else:
        n[2]
    # A bool test value may arrive in storage form (i8); normalise to
    # i1 so the comparisons below don't truncate a nonzero byte to false
    let sx =
      if isBoolType(s.typ):
        g.toBoolVal(g.genNode(s, true).v, s.typ)
      else:
        g.genNode(s, true).v

    let res = g.localAlloca(g.int1Ty, g.nn("inset.res", n))
    discard g.buildStore(g.constInt1(false), res)

    let strue = g.b.appendBasicBlockInContext(g.lc, g.nn("inset.true", n))

    let length = n[1].len
    let u = g.isUnsigned(s.typ)
    for i in 0 ..< length:
      let cmp =
        if n[1][i].kind == nkRange:
          let
            ax = g.genNode(n[1][i][0], true).v
            bx = g.genNode(n[1][i][1], true).v
            acmp = g.b.buildICmp(
              if u: llvm.IntUGE else: llvm.IntSGE,
              sx,
              g.buildTruncOrExt(ax, sx.typeOfX(), u),
              g.nn("inset.acmp", n),
            )
            bcmp = g.b.buildICmp(
              if u: llvm.IntULE else: llvm.IntSLE,
              sx,
              g.buildTruncOrExt(bx, sx.typeOfX(), u),
              g.nn("inset.bcmp", n),
            )

          g.b.buildAnd(acmp, bcmp, g.nn("inset.and", n))
        else:
          let ax = g.genNode(n[1][i], true).v
          g.b.buildICmp(
            llvm.IntEQ, sx, g.buildTruncOrExt(ax, sx.typeOfX(), u), g.nn("inset.cmp", n)
          )

      let snext = g.b.appendBasicBlockInContext(g.lc, g.nn("inset.next", n))
      discard g.b.buildCondBr(cmp, strue, snext)
      g.b.positionBuilderAtEnd(snext)

    let send = g.b.appendBasicBlockInContext(g.lc, g.nn("inset.end", n))
    discard g.b.buildBr(send)

    g.b.positionBuilderAtEnd(strue)
    discard g.buildStore(g.constInt1(true), res)
    discard g.b.buildBr(send)

    g.b.positionAndMoveToEnd(send)
    return LLValue(v: g.buildLoad2(g.int1Ty, res))

  let
    typ = skipTypes(n[1].typ, abstractVar)
    size = g.config.getSize(typ)
    ty = g.llType(typ)
    masked =
      if size <= 8:
        let
          ax = g.genNode(n[1], true).v
          bx = g.genNode(n[2], true).v
          mask = g.buildSetMask(ty, g.setElemIndex(typ, bx), size)
        g.b.buildAnd(ax, mask, g.nn("inset.masked", n))
      else:
        let
          ax = g.genNode(n[1], false).v
          bx = g.genNode(n[2], true).v
          (gep, mask) = g.buildSetGEPMask(ty, ax, g.setElemIndex(typ, bx))
          a = g.buildLoad2(ty.getElementType(), gep)
        g.b.buildAnd(a, mask, g.nn("inset.masked", n))

    v = g.b.buildICmp(
      llvm.IntNE, masked, masked.typeOfX().constNull(), g.nn("inset.result", n)
    )

  LLValue(v: v)

proc genMagicRepr(g: LLGen, n: PNode): LLValue =
  let t = skipTypes(n[1].typ, abstractVarRange)
  let v =
    case t.kind
    of tyInt .. tyInt64, tyUInt .. tyUInt64:
      let ax = g.genNode(n[1], true).v
      g.callCompilerProc("reprInt", [g.buildTruncOrExt(ax, g.primitives[tyInt], t)])
    of tyFloat .. tyFloat128:
      let ax = g.genNode(n[1], true).v
      g.callCompilerProc("reprFloat", [ax])
    of tyBool:
      let ax = g.genNode(n[1], true).v
      g.callCompilerProc("reprBool", [ax])
    of tyChar:
      let ax = g.genNode(n[1], true).v
      g.callCompilerProc("reprChar", [ax])
    of tyEnum, tyOrdinal:
      let ax = g.genNode(n[1], true).v
      let a = g.buildTruncOrExt(ax, g.primitives[tyInt], t)
      g.callCompilerProc("reprEnum", [a, g.genTypeInfoV1(t)])
    of tyString:
      let ax = g.genNode(n[1], true).v
      g.callCompilerProc("reprStr", [ax])
    of tySet:
      let ax = g.genNode(n[1], false).v
      g.callCompilerProc("reprSet", [ax, g.genTypeInfoV1(t)])
    of tyOpenArray, tyVarargs:
      let
        ax = g.buildLoadVar(n[1].typ, g.genNode(n[1], false).v)
        data = g.buildLoad2(g.ptrTy, g.buildOpenArrayDataGEP(ax))
        len = g.buildLoad2(g.intTy, g.buildOpenArrayLenGEP(ax))
      g.callCompilerProc("reprOpenArray", [data, len, g.genTypeInfoV1(t.elemType)])
    of tyCString, tyArray, tyUncheckedArray, tyRef, tyPtr, tyPointer, tyNil, tySequence:
      let ax = g.genNode(
        n[1], t.kind in {tyCString, tyRef, tyPtr, tyVar, tyPointer, tyLent, tySequence}
      ).v
      g.callCompilerProc("reprAny", [ax, g.genTypeInfoV1(t)])
    of tyEmpty, tyVoid:
      g.config.localError(n.info, "'repr' doesn't support 'void' type")
      nil
    else:
      let ax = g.genNode(n[1], false).v
      g.callCompilerProc("reprAny", [ax, g.genTypeInfoV1(t)])
  LLValue(v: v)

proc genMagicSetLengthStr(g: LLGen, n: PNode) =
  if optSeqDestructors in g.config.globalOptions:
    let
      p0 = g.genNode(n[1], false).v
      p1 = g.genNode(n[2], true).v
    discard g.callCompilerProc("setLengthStrV2", [p0, p1])
    return

  let
    ax = g.genNode(n[1], false)
    bx = g.genNode(n[2], true).v
    a = g.buildLoadValue(g.llType(n[1].typ), ax)
    newstr = g.callCompilerProc("setLengthStr", [a.v, bx])

  g.genRefAssign(ax, newstr)

proc genMagicSetLengthSeq(g: LLGen, n: PNode, noinit = false) =
  if optSeqDestructors in g.config.globalOptions:
    n[1] = makeAddr(n[1], g.idgen)
    discard g.genCall(nil, n, false, LLValue())
    return

  let
    axn =
      if n[1].kind in {nkAddr, nkHiddenAddr}:
        n[1][0]
      else:
        n[1]
    ax = g.genNode(axn, false)
    bx = g.genNode(n[2], true).v
    typ = n[1].typ.skipTypes({tyVar, tyLent} + abstractInst)
    ty = g.llType(typ)
    a =
      if optSeqDestructors in g.config.globalOptions:
        ax.v
      else:
        g.buildLoad2(ty, ax.v)
    trivial = g.constInt1(not (containsGarbageCollectedRef(typ) or hasDestructor(typ)))
    name = if noinit: "setLengthSeqUninit" else: "setLengthSeqV2"
    x = g.callCompilerProc(name, [a, g.genTypeInfoV1(typ), bx, trivial])

  g.genRefAssign(ax, x)

proc genMagicParallel(g: LLGen, n: PNode) =
  let n2 = g.graph.liftParallel(g.idgen, g.module.sym, n)
  g.genNode(n2)

proc genMagicSwap(g: LLGen, n: PNode) =
  g.cowBracket(n[1]) # prepare strings for assignment before loading pointers
  g.cowBracket(n[2])

  let
    ax = g.genNode(n[1], false)
    bx = g.genNode(n[2], false)
    lx = g.loadAssignment(n[1].typ)
    ty = g.llStorageType(n[1].typ)
    tmpx = LLValue(
      v: g.localAlloca(n[1].typ, g.nn("swap.tmp", n), init = true), storage: OnStack
    )

  g.genAssignment(tmpx, g.maybeLoadValue(ty, ax, lx), n[1].typ, {})
  g.genAssignment(ax, g.maybeLoadValue(ty, bx, lx), n[1].typ, {})
  g.genAssignment(bx, g.maybeLoadValue(ty, tmpx, lx), n[1].typ, {})

proc skipAddr(n: PNode): PNode =
  if n.kind in {nkAddr, nkHiddenAddr}:
    n[0]
  else:
    n

proc genMagicMove(g: LLGen, n: PNode, load: bool): LLValue =
  let
    ax = g.genNode(n[1], false)
    typ = n[1].typ
    lx = g.loadAssignment(typ)
    ty = g.llStorageType(typ)

  if n.len == 4:
    let
      axp = g.b.buildInboundsGEP2(ty, ax, [g.gep0, g.gep1], g.nn("move.a", n))
      ap = g.buildLoad2(g.ptrTy, axp.v)

      src = g.genNode(n[2], false)
      srcp = g.b.buildInboundsGEP2(ty, src, [g.gep0, g.gep1], g.nn("move.b", n))
      sp = g.buildLoad2(g.ptrTy, srcp.v)

      cmp = g.b.buildICmp(llvm.IntEQ, ap, sp, g.nn("cmp", n))
      moveit = g.b.appendBasicBlockInContext(g.lc, g.nn("move.do", n))
      done = g.b.appendBasicBlockInContext(g.lc, g.nn("nilcheck.done", n))

    discard g.b.buildCondBr(cmp, done, moveit)

    g.b.positionBuilderAtEnd(moveit)

    discard g.genNode(n[3], false)

    discard g.b.buildBr(done)

    g.b.positionBuilderAtEnd(done)

    let srcl = g.buildLoad2(ty, src.v)
    discard g.buildStore(srcl, ax.v)
    LLValue() # TODO ?
  else:
    let tmpx = LLValue(
      v: g.localAlloca(typ, g.nn("move.tmp", n[1]), init = true), storage: OnStack
    )

    if g.config.selectedGC in {gcArc, gcAtomicArc, gcOrc}:
      g.genAssignment(tmpx, g.maybeLoadValue(ty, ax, lx), typ, {})
      var op = getAttachedOp(g.graph, n.typ, attachedWasMoved)
      # only an explicitly overridden `=wasMoved` replaces the reset; a
      # synthesized one must not skip restoring embedded object type headers
      if op == nil or sfOverridden notin op.flags:
        g.callReset(n[1].skipAddr.typ, ax)
      else:
        let
          f = g.genFunctionWithBody(op).v
          fty = f.globalGetValueType()
        case skipTypes(n[1].skipAddr.typ, abstractVar + {tyStatic}).kind
        of tyOpenArray, tyVarargs:
          let oa = g.buildLoad2(g.llOpenArrayType(), ax.v)
          discard g.buildCall2(
            fty,
            f,
            [
              g.b.buildExtractValue(oa, 0, g.nn("p", ax.v)),
              g.b.buildExtractValue(oa, 1, g.nn("l", ax.v)),
            ],
            "",
          )
        else:
          discard g.buildCall2(fty, f, [ax.v], "")
    else:
      if n[1].kind == nkSym and isSinkParam(n[1].sym):
        let
          typ2 = typ.skipTypes({tySink})
          ty2 = g.llType(typ2)
          tmp2 = LLValue(
            v: g.localAlloca(typ2, g.nn("move.tmp2", n[1]), init = true),
            storage: OnStack,
          )

        g.genAssignment(
          tmp2, g.maybeLoadValue(ty, ax, lx), n[1].typ, {needToCopySinkParam}
        )
        g.genAssignment(tmpx, g.buildLoadValue(ty2, tmp2), n[1].typ, {})
        g.callReset(typ2, tmp2)
      else:
        g.genAssignment(tmpx, g.maybeLoadValue(ty, ax, lx), n[1].typ, {})
      g.callReset(n[1].skipAddr.typ, ax)

    g.maybeLoadValue(ty, tmpx, load)

proc genMagicDestroy(g: LLGen, n: PNode) =
  if optSeqDestructors in g.config.globalOptions:
    let
      arg = n[1].skipAddr
      t = arg.typ.skipTypes(abstractInst)
    case t.kind
    of tyString, tySequence:
      let
        a = g.genNode(arg, true)
        payload = g.b.buildExtractValue(a, 1, g.nn("payload", a))
      g.withNotNil(payload.v):
        # if $1.p->cap & NIM_STRLIT_FLAG
        let
          cap = g.buildLoad2(g.intTy, payload.v, g.nn("cap", a))
          strlit = g.b.buildAnd(cap, g.constNimInt(g.strLitFlag), g.nn("sl", a))
          cond = g.b.buildICmp(llvm.IntNE, strlit, g.intTy.constNull(), g.nn("cond", a))
          islit = g.b.appendBasicBlockInContext(g.lc, g.nn("islit", a))
          done = g.b.appendBasicBlockInContext(g.lc, g.nn("done", a))
        discard g.b.buildCondBr(cond, done, islit)
        g.b.positionBuilderAtEnd(islit)

        if t.kind == tyString:
          if optThreads in g.config.globalOptions:
            discard g.callCompilerProc("deallocShared", [payload.v])
          else:
            discard g.callCompilerProc("dealloc", [payload.v])
        else:
          let
            elemTy = g.llStorageType(t.elementType)
            align = g.constNimInt(g.getBestAlign(t.elementType, elemTy))
          discard g.callCompilerProc("alignedDealloc", [payload.v, align])
        discard g.b.buildBr(done)
        g.b.positionBuilderAtEnd(done)
    else:
      discard "nothing to do"
  else:
    g.config.internalError("TODO: mDestroy")
    discard

proc genMagicAccessEnv(g: LLGen, n: PNode, load: bool): LLValue =
  let
    p = g.genNode(n[1], false)
    env = g.buildClosureEnvGEP(p.v)

  LLValue(v: g.maybeLoadValue(g.ptrTy, env, load))

proc genMagicWasMoved(g: LLGen, n: PNode) =
  g.callReset(n[1].skipAddr.typ, g.genNode(n[1], false))

proc genMagicDefault(g: LLGen, n: PNode, load: bool): LLValue =
  let
    typ = n.typ.skipTypes(abstractInst)
    ty = g.llStorageType(typ)

  if typ.kind != tyObject or typ.isObjLackingTypeField():
    if typ.kind == tyArray or not load:
      let v = g.m.addGlobal(ty, g.nn(".default", n))

      v.setInitializer(ty.constNull())
      v.setGlobalConstant(llvm.True)
      v.setLinkage(llvm.PrivateLinkage)
      LLValue(v: v, lode: n, storage: OnStatic)
    else:
      LLValue(v: ty.constNull(), lode: n, storage: OnStack)
  else:
    let v = g.localAlloca(typ, g.nn("default.tmp", n), init = true)

    LLValue(v: g.maybeLoadValue(ty, v, load), lode: n, storage: OnStack)

proc genMagicIsNil(g: LLGen, n: PNode): LLValue =
  let ax = g.genNode(n[1], true)

  let typ = skipTypes(n[1].typ, abstractPtrs)
  let v =
    if typ.kind == tyProc and typ.callConv == ccClosure:
      g.b.buildICmp(
        llvm.IntEQ,
        g.b.buildExtractValue(ax, 0, g.nn("isnil.prc", n)).v,
        g.nullPtr,
        g.nn("isnil", n),
      )
    else:
      g.b.buildICmp(llvm.IntEQ, ax.v, ax.v.typeOfX().constNull(), g.nn("isnil", n))
  LLValue(v: v)

proc genMagicArrToSeq(g: LLGen, n: PNode): LLValue =
  if n[1].kind == nkBracket:
    n[1].typ = n.typ
    return g.genNode(n[1], true)

  let
    ty = g.llType(n.typ)
    seqTy = g.llSeqPayloadType(n.typ)
    tmp = LLValue(v: g.localAlloca(n.typ, g.nn("arrtoseq", n)), storage: OnStack)
    l = g.config.lengthOrd(skipTypes(n[1].typ, abstractInst))
    elemTyp = n[1].typ.skipTypes(abstractInst).elemType()
    elemTy = g.llStorageType(elemTyp)
    lx = g.loadAssignment(elemTyp)

  if optSeqDestructors in g.config.globalOptions:
    let dl = g.m.getModuleDataLayout()

    let s = g.callCompilerProc(
      "newSeqPayload",
      [
        g.constNimInt(l),
        g.constNimInt(int dl.aBISizeOfType(elemTy)),
        g.constNimInt(g.getBestAlign(elemTyp, elemTy)),
      ],
    )
    discard g.buildStore(g.constNimInt(l), tmp.v)
    discard g.buildStore(
      s, g.b.buildInboundsGEP2(ty, tmp.v, [g.gep0, g.gep1], g.nn("payload", n))
    )
  else:
    g.buildStoreNull(ty, tmp.v)
    g.genNewSeqAux(tmp, n.typ, g.constNimInt(l))

  # In-flight values can be considered to live OnHeap
  let
    tmpl = g.buildLoadValue(tmp.v.getAllocatedType(), tmp)
    src = g.genNode(n[1], true)

  for i in 0 ..< l.toInt():
    let
      tgt = g.buildNimSeqDataGEP(seqTy, tmpl, g.constGEPIdx(i))
      srcg = g.b.buildInboundsGEP2(
        elemTy, src, [g.constGEPIdx(i)], g.nn("arrtoseq.gep" & $i, n)
      )
    g.genAssignment(tgt, g.maybeLoadValue(elemTyp, srcg, lx), elemTyp, {needToCopy})

  tmpl

proc genMagicSpawn(g: LLGen, n: PNode): LLValue =
  let n2 = g.graph.wrapProcForSpawn(g.idgen, g.module.sym, n, n.typ, nil, nil)
  g.genNode(n2, true)

proc genMagicDeepCopy(g: LLGen, n: PNode) =
  let
    x =
      if n[1].kind in {nkAddr, nkHiddenAddr}:
        n[1][0]
      else:
        n[1]
    ax = g.genNode(x, false).v
    ty = n[2].typ.skipTypes(abstractVarRange)

  case ty.kind
  of tyPtr, tyRef, tyProc, tyTuple, tyObject, tyArray, tyUncheckedArray:
    let bx = g.genNode(n[2], false).v
    discard g.callCompilerProc("genericDeepCopy", [ax, bx, g.genTypeInfoV1(ty)])
  of tySequence, tyString:
    if optTinyRtti in g.config.globalOptions:
      let bx = g.genNode(n[2], false).v
      discard g.callCompilerProc("genericDeepCopy", [ax, bx, g.genTypeInfoV1(ty)])
    else:
      let bx = g.genNode(n[2], true).v
      discard g.callCompilerProc("genericSeqDeepCopy", [ax, bx, g.genTypeInfoV1(ty)])
  of tyOpenArray, tyVarargs:
    g.config.internalError(n.info, "todo")
  of tySet:
    let size = g.config.getSize(ty)

    if size <= 8:
      let bx = g.genNode(n[2], true).v
      discard g.buildStore(bx, ax)
    else:
      let bx = g.genNode(n[2], false).v
      g.callMemcpy(ax, bx, g.constStoreSize(ax.typeOfX().getElementType()))
  of tyPointer,
      tyChar,
      tyBool,
      tyEnum,
      tyCString,
      tyInt .. tyUInt64,
      tyRange,
      tyVar,
      tyLent:
    let bx = g.genNode(n[2], true).v
    discard g.buildStore(ty, bx, ax)
  else:
    g.config.internalError(n.info, "genDeepCopy: " & $ty.kind)

proc genMagicGetTypeInfo(g: LLGen, n: PNode): LLValue =
  let typ = n[1].typ.skipTypes(abstractVarRange)
  LLValue(v: g.genTypeInfoV1(typ))

proc genMagicGetTypeInfoV2(g: LLGen, n: PNode): LLValue =
  let
    typ = n[1].typ
    v =
      if isFinal(typ) or n[0].sym.name.s != "getDynamicTypeInfo":
        g.genTypeInfoV2(typ)
      else:
        let ax = g.genNode(n[1], false)

        g.buildLoad2(g.ptrTy, ax.v)
  LLValue(v: v, storage: OnStatic)

proc genMagicAccessTypeField(g: LLGen, n: PNode, load: bool): LLValue =
  let ax = g.genNode(n[1], false)

  LLValue(v: g.maybeLoadValue(g.ptrTy, ax.v, load), lode: n, storage: OnStatic)

proc genMagic(g: LLGen, n: PNode, load: bool, dest: LLValue): LLValue =
  var op = n[0].sym.magic
  p("genMagic " & $op, n[0], g.depth + 1)
  case op
  of mHigh:
    result = g.genMagicHigh(n)
  of mSizeOf:
    result = g.genMagicSizeOf(n)
  of mAlignOf:
    result = g.genMagicAlignOf(n)
  of mOf:
    result = g.genMagicOf(n)
  of mEcho:
    g.genMagicEcho(n)
  of mInc:
    g.genMagicIncDec(n, llvm.Add)
  of mDec:
    g.genMagicIncDec(n, llvm.Sub)
  of mOrd:
    result = g.genMagicOrd(n)
  of mNew:
    g.genMagicNew(n)
  of mNewFinalize:
    g.genMagicNewFinalize(n)
  of mNewSeq:
    g.genMagicNewSeq(n)
  of mNewSeqOfCap:
    result = g.genMagicNewSeqOfCap(n)
  of mLengthOpenArray:
    result = g.genMagicLength(n)
  of mLengthStr:
    result = g.genMagicLength(n)
  of mLengthArray:
    result = g.genMagicLength(n)
  of mLengthSeq:
    result = g.genMagicLength(n)
  of mIncl:
    g.genMagicIncl(n)
  of mExcl:
    g.genMagicExcl(n)
  of mCard:
    result = g.genMagicCard(n)
  of mChr:
    result = g.genMagicChr(n)
  of mGCref:
    g.genMagicGCref(n)
  of mGCunref:
    g.genMagicGCunref(n)
  of mAddI:
    result = g.genMagicBinOpOverflow(n, llvm.Add)
  of mSubI:
    result = g.genMagicBinOpOverflow(n, llvm.Sub)
  of mMulI:
    result = g.genMagicBinOpOverflow(n, llvm.Mul)
  of mDivI:
    result = g.genMagicBinOpOverflow(n, llvm.SDiv)
  of mModI:
    result = g.genMagicBinOpOverflow(n, llvm.SRem)
  # TODO verify
  of mSucc:
    result = g.genMagicBinOpOverflow(n, llvm.Add)
  of mPred:
    result = g.genMagicBinOpOverflow(n, llvm.Sub)
  of mAddF64:
    result = g.genMagicBinOpF(n, llvm.FAdd)
  of mSubF64:
    result = g.genMagicBinOpF(n, llvm.FSub)
  of mMulF64:
    result = g.genMagicBinOpF(n, llvm.FMul)
  of mDivF64:
    result = g.genMagicBinOpF(n, llvm.FDiv)
  of mShrI:
    result = g.genMagicBinOpMask(n, llvm.LShr)
  of mShlI:
    result = g.genMagicBinOpMask(n, llvm.Shl)
  of mAShrI:
    result = g.genMagicBinOpMask(n, llvm.AShr)
  of mBitandI:
    result = g.genMagicBinOp(n, llvm.And)
  of mBitorI:
    result = g.genMagicBinOp(n, llvm.Or)
  of mBitxorI:
    result = g.genMagicBinOp(n, llvm.Xor)
  of mMinI:
    result = g.genMagicMinMaxI(n, llvm.IntSLE)
  # sign
  of mMaxI:
    result = g.genMagicMinMaxI(n, llvm.IntSGE)
  # sign
  of mAddU:
    result = g.genMagicBinOp(n, llvm.Add)
  of mSubU:
    result = g.genMagicBinOp(n, llvm.Sub)
  of mMulU:
    result = g.genMagicBinOp(n, llvm.Mul)
  of mDivU:
    result = g.genMagicBinOp(n, llvm.UDiv)
  of mModU:
    result = g.genMagicBinOp(n, llvm.URem)
  # TODO verify
  of mEqI:
    result = g.genMagicCmpI(n, llvm.IntEQ)
  of mLeI:
    result = g.genMagicCmpI(n, llvm.IntSLE)
  of mLtI:
    result = g.genMagicCmpI(n, llvm.IntSLT)
  of mEqF64:
    result = g.genMagicCmpF(n, llvm.RealOEQ)
  # TODO ordered?
  of mLeF64:
    result = g.genMagicCmpF(n, llvm.RealOLE)
  # TODO ordered?
  of mLtF64:
    result = g.genMagicCmpF(n, llvm.RealOLT)
  # TODO ordered?
  of mLeU:
    result = g.genMagicCmpI(n, llvm.IntULE)
  of mLtU:
    result = g.genMagicCmpI(n, llvm.IntULT)
  of mEqEnum:
    result = g.genMagicCmpI(n, llvm.IntEQ)
  of mLeEnum:
    result = g.genMagicCmpI(n, llvm.IntULE)
  # TODO underlying
  of mLtEnum:
    result = g.genMagicCmpI(n, llvm.IntULT)
  # TODO underlying
  of mEqCh:
    result = g.genMagicCmpI(n, llvm.IntEQ)
  of mLeCh:
    result = g.genMagicCmpI(n, llvm.IntULE)
  of mLtCh:
    result = g.genMagicCmpI(n, llvm.IntULT)
  of mEqB:
    result = g.genMagicCmpI(n, llvm.IntEQ)
  of mLeB:
    result = g.genMagicCmpI(n, llvm.IntULE)
  of mLtB:
    result = g.genMagicCmpI(n, llvm.IntULT)
  of mEqRef:
    result = g.genMagicCmpI(n, llvm.IntEQ)
  of mLePtr:
    result = g.genMagicCmpI(n, llvm.IntULE)
  of mLtPtr:
    result = g.genMagicCmpI(n, llvm.IntULT)
  of mXor:
    result = g.genMagicCmpI(n, llvm.IntNE)
  of mEqCString:
    result = g.genMagicEqCString(n, load, dest)
  of mEqProc:
    result = g.genMagicEqProc(n)
  of mUnaryMinusI, mUnaryMinusI64:
    result = g.genMagicUnaryMinus(n)
  of mAbsI:
    result = g.genMagicAbsI(n)
  of mNot:
    result = g.genMagicNot(n)
  of mBitnotI:
    result = g.genMagicBitnot(n)
  of mUnaryMinusF64:
    result = g.genMagicUnaryMinusF64(n)
  of mCharToStr:
    result = g.genMagicToStr(n, "nimCharToStr")
  of mBoolToStr:
    result = g.genMagicToStr(n, "nimBoolToStr")
  of mCStrToStr:
    result = g.genMagicToStr(n, "cstrToNimstr")
  of mStrToStr:
    result = g.genMagicStrToStr(n)
  of mEnumToStr:
    result = g.genMagicEnumToStr(n)
  of mAnd, mOr:
    result = g.genMagicAndOr(n)
  of mEqStr:
    result = g.genMagicEqStr(n)
  of mLeStr:
    result = g.genMagicLeStr(n)
  of mLtStr:
    result = g.genMagicLtStr(n)
  of mEqSet:
    result = g.genMagicEqSet(n)
  of mLeSet:
    result = g.genMagicSetCmp(false, n)
  of mLtSet:
    result = g.genMagicSetCmp(true, n)
  of mMulSet:
    result = g.genMagicSetBinOp(llvm.And, false, n)
  of mPlusSet:
    result = g.genMagicSetBinOp(llvm.Or, false, n)
  of mMinusSet:
    result = g.genMagicSetBinOp(llvm.And, true, n)
  of mXorSet:
    result = g.genMagicSetBinOp(llvm.Xor, false, n)
  of mConStrStr:
    result = g.genMagicConStrStr(n)
  of mDotDot:
    result = g.genMagicDotDot(n, load, dest)
  of mAppendStrCh:
    g.genMagicAppendStrCh(n)
  of mAppendStrStr:
    g.genMagicAppendStrStr(n)
  of mAppendSeqElem:
    g.genMagicAppendSeqElem(n)
  of mInSet:
    result = g.genMagicInSet(n)
  of mRepr:
    result = g.genMagicRepr(n)
  of mExit:
    discard g.genCall(nil, n, false, LLValue())
  of mSetLengthStr:
    g.genMagicSetLengthStr(n)
  of mSetLengthSeq:
    g.genMagicSetLengthSeq(n)
  of mSetLengthSeqUninit:
    g.genMagicSetLengthSeq(n, noinit = true)
  of mParallel:
    g.genMagicParallel(n)
  of mSwap:
    g.genMagicSwap(n)
  of mMove:
    result = g.genMagicMove(n, load)
  of mDestroy:
    g.genMagicDestroy(n)
  of mAccessEnv:
    result = g.genMagicAccessEnv(n, load)
  of mWasMoved:
    g.genMagicWasMoved(n)
  of mDefault, mZeroDefault:
    result = g.genMagicDefault(n, load)
  of mIsNil:
    result = g.genMagicIsNil(n)
  of mArrToSeq:
    result = g.genMagicArrToSeq(n)
  of mNewString, mNewStringOfCap, mParseBiggestFloat:
    result = g.genMagicCall(n, load, dest)
  of mSpawn:
    result = g.genMagicSpawn(n)
  of mDeepCopy:
    g.genMagicDeepCopy(n)
  of mGetTypeInfo:
    result = g.genMagicGetTypeInfo(n)
  of mGetTypeInfoV2:
    result = g.genMagicGetTypeInfoV2(n)
  of mAccessTypeField:
    result = g.genMagicAccessTypeField(n, load)
  of generatedMagics:
    # TODO these are magics, but for some reason they don't have the loc.snippet set
    result = g.genCall(nil, n, load, dest)
  of mSlice:
    result = g.genMagicSlice(n, load, n.typ)
  of mEnsureMove:
    result = g.genNode(n[1], load)
  of mDup:
    result = g.genNode(n[1], load)
  of mAsgn:
    let kind = if n[0].sym.name.s == "=sink": nkSinkAsgn else: nkAsgn
    let arg = n[1]
    var lhs = arg.skipHiddenAddr
    if lhs == arg and arg.typ != nil and
        arg.typ.skipTypes(abstractInst).kind in {tyVar, tyLent}:
      # the argument is already an address (e.g. a `var T` parameter that is
      # passed on), so we need to dereference it:
      lhs = newDeref(arg)
    let nx = newTreeI(kind, n.info, lhs, n[2])
    nx.typ = n.typ
    g.genNode(nx, load, dest)
  else:
    g.config.internalError(n.info, "Unhandled magic: " & $op)

# Nodes
proc maybeConstPtr(g: LLGen, n: PNode, v: llvm.ValueRef, load: bool): LLValue =
  let c =
    if load and v.typeOfX.getTypeKind() != llvm.ArrayTypeKind:
      v
    else:
      # May need to load array pointer
      g.m.addPrivateConstant(v, g.nn(".const", n))
  LLValue(v: c, lode: n, storage: OnStatic)

proc genNodeSym(g: LLGen, n: PNode, load: bool): LLValue =
  let sym = n.sym
  case sym.kind
  of skVar, skLet, skTemp, skResult, skForVar:
    if {sfGlobal, sfThread} * sym.flags != {}:
      if sfCompileTime in sym.flags and sym.id notin g.symbols:
        genSingleVar(g, sym, n, astdef(sym))
    let v =
      if lfHeader in sym.loc.flags or lfNoDecl in sym.loc.flags:
        g.externGlobal(sym)
      elif sfGlobal in sym.flags:
        g.genGlobal(n, false)
      else:
        g.symbols[sym.id]

    if load and v.v.typeOfX().getTypeKind() == llvm.PointerTypeKind:
      if sfVolatile in sym.flags and isBoolType(sym.typ):
        # Volatile belongs on the storage-form (i8) load itself
        let ld = g.buildLoad2(sym.typ, v.v, g.nn("", n.info))
        ld.setVolatile(llvm.True)
        LLValue(v: ld, lode: v.lode, storage: v.storage)
      else:
        # Load in storage form (bool: i8); value uses narrow on demand
        let tmp = g.buildLoadValue(sym.typ, v, g.nn("", n.info))
        if sfVolatile in sym.flags:
          # TODO writes...
          tmp.v.setVolatile(llvm.True)
        tmp
    else:
      v
  of skParam:
    var v =
      if sym.name.s == closureEnvParamName and g.f.envSym != nil:
        g.symbols[g.f.envSym.id]
      else:
        g.symbols[sym.id]
    if g.llPassAsPtr(sym, g.f.sym.typ[0]):
      v = g.buildLoadValue(g.ptrTy, v)

    g.maybeLoadValue(sym.typ, v, load)
  of skType:
    LLValue(v: g.genTypeInfo(sym.typ))
  of skMethod:
    if {sfDispatcher, sfForward} * sym.flags != {}:
      g.genFunction(sym)
    else:
      g.genFunctionWithBody(sym)
  of skProc, skConverter, skIterator, skFunc:
    if sfCompileTime in sym.flags:
      g.config.localError(
        n.info, "request to generate code for .compileTime proc: " & sym.name.s
      )

    var v = g.genFunctionWithBody(sym)
    if lfDynamicLib in sym.loc.flags:
      v = g.buildLoadValue(g.ptrTy, v, g.nn("dynlib.load", v))
    v
  of skConst:
    let
      v = g.genConst(n)
      ty = g.llStorageType(n.typ)

    g.maybeLoadValue(
      ty, v, load and v.v.typeOfX().getTypeKind() == llvm.PointerTypeKind
    )
  of skEnumField:
    LLValue(v: g.llType(sym.typ).constInt(sym.position.culonglong, llvm.False))
  else:
    g.config.internalError(n.info, "Unhandled nodesym kind: " & $sym.kind)
    LLValue()

proc genNodeIntLit(g: LLGen, n: PNode, load: bool): LLValue =
  let
    ty = g.llType(n.typ)
    v =
      case ty.getTypeKind
      of llvm.PointerTypeKind:
        llvm.constIntToPtr(
          g.primitives[tyUInt].constInt(n.intVal.culonglong, llvm.False), ty
        )
      of llvm.HalfTypeKind .. llvm.PPC_FP128TypeKind:
        # This is pretty nuts, but an example can be seen in `lib/pure/json.nim`
        # where `Q7` gets initialized..
        llvm.constReal(ty, n.intVal.cdouble)
      else:
        case ty.getIntTypeWidth()
        of 1:
          ty.constInt(uint8(n.intVal).culonglong, llvm.False)
        of 8:
          ty.constInt(uint8(n.intVal).culonglong, llvm.False)
        of 16:
          ty.constInt(uint16(n.intVal).culonglong, llvm.False)
        of 32:
          ty.constInt(uint32(n.intVal).culonglong, llvm.False)
        of 64:
          ty.constInt(uint64(n.intVal).culonglong, llvm.False)
        else:
          raiseAssert "unknown bit count"

  g.maybeConstPtr(n, v, load)

proc genNodeFloatLit(g: LLGen, n: PNode, load: bool): LLValue =
  let
    ty = g.llType(n.typ)
    v = llvm.constReal(ty, n.floatVal)

  g.maybeConstPtr(n, v, load)

proc genNodeStrLit(g: LLGen, n: PNode, load: bool): LLValue =
  let
    tt =
      if n.typ == nil:
        getSysType(g.graph, n.info, tyString)
      else:
        n.typ

    typ =
      tt.skipTypes(abstractVarRange + {tyStatic, tyUserTypeClass, tyUserTypeClassInst})
    ty = g.llType(typ)
  case typ.kind
  of tyString:
    if n.strVal.len == 0:
      g.maybeConstPtr(n, ty.constNull(), load)
    else:
      let lit = g.genStrLit(n.strVal)

      g.maybeConstPtr(n, lit, load)
  of tyCstring:
    LLValue(v: g.constCStringPtr(n.strVal), lode: n, storage: OnStatic)
  else:
    g.config.internalError("Unknown string literal kind: " & $typ.kind)
    LLValue()

proc genNodeNilLit(g: LLGen, n: PNode, load: bool): LLValue =
  # proc x() = nil
  if n.typ.isEmptyType:
    return LLValue()

  let
    ty = g.llType(n.typ.skipTypes(abstractVarRange))
    v = ty.constNull()

  g.maybeConstPtr(n, v, load)

proc genNodeCall(g: LLGen, n: PNode, load: bool, dest: LLValue): LLValue =
  let nf = n[namePos]

  if nf.kind == nkSym:
    let sym = nf.sym
    if sym.magic != mNone:
      return g.genMagic(n, load, dest)

  g.genCall(nil, n, load, dest)

proc genNodeIdentDefs(g: LLGen, n: PNode) =
  for s in n.sons:
    p("genIdentDefsStmt", s, g.depth + 1)
  if n[0].kind == nkSym:
    g.genSingleVar(n)
  else:
    g.genClosureVar(n)

proc genNodeVarTuple(g: LLGen, n: PNode) =
  for s in n.sons[0 .. n.len - 3]:
    if s.kind != nkSym:
      g.genNode(g.graph.lowerTupleUnpacking(n, g.idgen, g.module.sym))
      return

  let
    t = g.genNode(n.lastSon, false)
    ty = g.llType(n.lastSon.typ)

  for i in 0 .. n.len - 3:
    let
      vn = n[i]
      v = vn.sym

      x =
        if sfGlobal in v.flags:
          let tmp = g.genGlobal(vn, false)
          g.genObjectInit(v.typ, tmp.v)
          g.registerGcRoot(v, tmp.v)
          tmp
        else:
          let tmp = g.genLocal(vn)
          g.initLocalVar(v, v.typ, tmp.v, g.isAssignedImmediately(n.lastSon))
          tmp

    let
      tv = g.b.buildStructGEP2(ty, t, cuint i, g.nn("vartuple.field" & $i, vn))
      lx = g.loadAssignment(vn.typ)

    g.genAssignment(x, g.maybeLoadValue(vn.typ, tv, lx), vn.typ, v.assignCopy)

proc genNodePar(g: LLGen, n: PNode, load: bool, dest: LLValue): LLValue =
  if n.isDeepConstExprLL() and dest.v == nil and
      optSeqDestructors notin g.config.globalOptions:
    let v = g.genConstInitializer(n, n.typ)
    return g.maybeConstPtr(n, v, load)

  let
    useTmp = dest.v == nil or dest.lode == nil or (isPartOf(dest.lode, n) != arNo)
    ty = g.llType(n.typ)
    v =
      if useTmp:
        let tmp = LLValue(
          v: g.localAlloca(n.typ, g.nn("par", n), init = true),
          lode: n,
          storage: OnStack,
        )
        tmp
      else:
        dest

  for i in 0 ..< n.len:
    var s = n[i]

    if s.kind == nkExprColonExpr:
      s = s[1]
    let
      tgt = g.b.buildStructGEP2(ty, v, cuint i, g.nn("par.gep.field" & $i, n))
      bx = g.genAsgnNode(s, s.typ, tgt)

    g.genAssignment(tgt, bx, s.typ, {needToCopy})

  if useTmp:
    g.maybeLoadValue(ty, v, load)
  else:
    LLValue()

proc genFieldCheck(g: LLGen, n: PNode, v: LLValue, field: PSym) =
  let typ = skipTypes(n[0][0].typ, abstractInst + tyUserTypeClasses)

  for i in 1 ..< n.len:
    var it = n[i]
    let op = it[0].sym
    if op.magic == mNot:
      it = it[1]

    let
      tags = it[2].skipConv.sym
      tagTy = g.llStorageType(tags.typ)
      tagGEP = g.toGEP(v.v, g.fieldIndex(typ, tags), g.nn("fchck.tag.gep", tags))
      tag = g.buildLoad2(tagTy, tagGEP)
      uTyp = skipTypes(it[1].typ, abstractVar)
      uTy = g.llType(uTyp)
      uSize = getSize(g.config, uTyp)
      u =
        if uSize <= 8:
          g.genNode(it[1], true).v
        else:
          let
            tmp = g.genNode(it[1], false).v
            gep = g.buildSetGEP(uTy, tmp, tag)

          g.buildLoad2(g.int8Ty, gep)
      mask = g.buildSetMask(uTy, tag, uSize)
      masked = g.b.buildAnd(u, mask, g.nn("masked", tag))
      cmped = g.b.buildICmp(
        llvm.IntEQ, masked, masked.typeOfX().constNull(), g.nn("cmp", tag)
      )
      notted =
        if op.magic == mNot:
          g.b.buildNot(cmped, g.nn("not", cmped))
        else:
          cmped
      msg = g.config.genFieldDefect(field.name.s, tags)
    g.callRaise(notted, "raiseFieldError", [g.genStrLit(msg)])

proc genNodeObjConstr(g: LLGen, n: PNode, load: bool, dest: LLValue): LLValue =
  ## Object construction - either a fresh instance or in-place depending on
  ## `dest`
  if n.isDeepConstExprLL() and dest.v == nil and
      optSeqDestructors notin g.config.globalOptions:
    let v = g.genConstInitializer(n, n.typ)
    return g.maybeConstPtr(n, v, load)

  var
    typ = n.typ.skipTypes(abstractInstOwned)
    ty = g.llType(typ)
    isRef = typ.kind == tyRef
    # A temporary is needed only when there is no writable destination or the
    # constructor produces a ref. Aliasing between the field values and the
    # destination is *not* a reason to bail out to a temporary: it is handled
    # by hoisting the field values below, exactly as in the C backend's
    # `genObjConstr` (bug #26417).
    useTmp = dest.v == nil or dest.lode == nil or isRef

  # If only aliasing prevents the construction in place, the field values are
  # evaluated into field sized temporaries first instead of constructing the
  # whole (potentially huge) object in a temporary (bug #26417).
  # The reverse check (`pfBidirectional`) is required: a field value can read
  # the destination through another `var` parameter or a pointer (bug
  # #26687). It is decided by the roots of the locations the values read, so a
  # read of a local or of an unrelated parameter does not count (bug #26904).
  var hoisted: seq[LLValue] = @[]
  if not useTmp and isPartOf(dest.lode, n, {pfStructural, pfBidirectional}) != arNo:
    for i in 1 ..< n.len:
      if n[i].firstSon.typ.skipTypes(abstractVar).kind in {tyOpenArray, tyVarargs}:
        useTmp = true
        break
    if not useTmp:
      for i in 1 ..< n.len:
        let it = n[i]
        if nfPreventCg in it.flags or isInertValue(it.secondSon):
          hoisted.add LLValue()
        else:
          # Evaluate the field value into a field sized temporary *before* the
          # destination is reset, so a value that aliases the destination at
          # runtime (e.g. `c = C(data: o.c.data)` called with `c` and `o.c`
          # aliasing) is not clobbered by the reset. This mirrors the C backend's
          # `getTemp` + `expr` hoist in `genObjConstr` (bug #26869); capturing
          # only the value's location is not enough for aggregates, which are
          # copied by the reset/assignment that follows.
          let val = it.secondSon
          let ftyp = val.typ.skipTypes(abstractInstOwned)
          let tmp = g.localAlloca(ftyp, g.nn("hoisted", val))
          let tmpLoc = LLValue(v: tmp, storage: OnStack)
          let bx = g.genAsgnNode(val, ftyp, tmpLoc)
          g.genAssignment(tmpLoc, bx, ftyp, {needToCopy})
          # The field loop feeds the hoisted value to `genAssignment`, which
          # expects a loaded value for `loadAssignment` types (scalars, refs,
          # seqs) and the *address* of the data for aggregates (it memcpy's
          # from it). Mirror those two forms.
          let hv =
            if g.loadAssignment(ftyp):
              g.buildLoad2(ftyp, tmp)
            else:
              tmp
          hoisted.add LLValue(v: hv, lode: val, storage: OnStack, temp: true)

  let v =
    if useTmp:
      if isRef:
        let tmp = LLValue(v: g.localAlloca(typ, g.nn("objconstr", n)), storage: OnStack)
        g.rawGenNew(tmp, nil, typ)
        typ = typ.elementType
        ty = g.llType(typ)
        LLValue(
          v: g.buildLoad2(tmp.v.getAllocatedType(), tmp.v),
          lode: tmp.lode,
          storage: OnHeap,
        )
      else:
        LLValue(
          v: g.localAlloca(typ, g.nn("objconstr", n), init = true), storage: OnStack
        )
    else:
      g.callReset(typ, dest)
      dest
  for i in 1 ..< n.len:
    let s = n[i]
    if nfPreventCg in s.flags:
      continue # inactive case branch

    if s.len == 3 and optFieldCheck in g.f.options:
      g.genFieldCheck(s[2], v, s[0].sym)

    let
      gep = LLValue(
        v: g.toGEP(v.v, g.fieldIndex(typ, s[0].sym), "objconstr"),
        lode: s[1],
        storage: v.storage,
        # the field lives in a fresh compiler temporary when the object itself
        # is a temporary; as in the C backend's genFieldObjConstr (locTemp),
        # such a field cannot alias the field values being assigned to it
        temp: useTmp,
      )
      bx =
        if i - 1 < hoisted.len and hoisted[i - 1].v != nil:
          # the value was already evaluated into a temporary before the reset
          hoisted[i - 1]
        else:
          g.genAsgnNode(s[1], s[0].sym.typ, gep)
    g.genAssignment(gep, bx, s[0].sym.typ, {needToCopy})

  if useTmp:
    if load and not isRef:
      LLValue(v: g.buildLoad2(ty, v.v), lode: n, storage: OnStack)
    elif not load and isRef:
      let tmp = g.localAlloca(typ, g.nn("objconstr", n))
      discard g.buildStore(v.v, tmp)
      LLValue(v: tmp, storage: OnStack)
    else:
      v
  else:
    LLValue()

proc genNodeCurly(g: LLGen, n: PNode, load: bool): LLValue =
  if n.isDeepConstExprLL():
    let v = g.genConstInitializer(n, n.typ)
    return g.maybeConstPtr(n, v, load)

  let
    typ = n.typ
    size = g.config.getSize(typ.skipTypes(abstractVar))
    ty = g.llType(typ)
    tmp = g.localAlloca(typ, g.nn("curly", n), init = true)

  if size <= 8:
    for s in n:
      if s.kind == nkRange:
        withRangeItems(it, typ, s):
          let
            mask = g.buildSetMask(ty, g.setElemIndex(typ, it), size)
            v = g.buildLoad2(ty, tmp)
            masked = g.b.buildOr(v, mask, g.nn("curly.masked", n))
          discard g.buildStore(masked, tmp)
      else:
        let
          ax = g.genNode(s, true).v
          mask = g.buildSetMask(ty, g.setElemIndex(typ, ax), size)
          v = g.buildLoad2(ty, tmp)
          masked = g.b.buildOr(v, mask, g.nn("curly.masked", n))
        discard g.buildStore(masked, tmp)
  else:
    for s in n:
      if s.kind == nkRange:
        withRangeItems(it, typ, s):
          let
            (gep, mask) = g.buildSetGEPMask(ty, tmp, g.setElemIndex(typ, it))
            v = g.buildLoad2(ty.getElementType(), gep)
            masked = g.b.buildOr(v, mask, g.nn("curly.masked", n))
          discard g.buildStore(masked, gep)
      else:
        let
          ax = g.genNode(s, true).v
          (gep, mask) = g.buildSetGEPMask(ty, tmp, g.setElemIndex(typ, ax))
          v = g.buildLoad2(ty.getElementType(), gep)
          masked = g.b.buildOr(v, mask, g.nn("curly.masked", n))
        discard g.buildStore(masked, gep)

  LLValue(v: g.maybeLoadValue(ty, tmp, load), lode: n, storage: OnStack)

proc genNodeBracket(g: LLGen, n: PNode, load: bool): LLValue =
  let
    typ = n.typ.skipTypes(abstractVarRange)
    ty = g.llType(typ)
  if n.isDeepConstExprLL() and optSeqDestructors notin g.config.globalOptions:
    let v = g.genConstInitializer(n, n.typ)
    return g.maybeConstPtr(n, v, load)

  case typ.kind
  of tyArray, tyUncheckedArray:
    result = LLvalue(
      v: g.localAlloca(typ, g.nn("bracket.arr", n), init = true),
      lode: n,
      storage: OnStack,
    )
    for i in 0 ..< n.len:
      let
        gep = g.b.buildInboundsGEP2(
          ty, result, [g.gep0, g.constGEPIdx(i)], g.nn("bracket.n", n)
        )
        bx = g.genAsgnNode(n[i], typ.elemType, gep)
      g.genAssignment(gep, bx, typ.elemType, {needToCopy})

    result = g.maybeLoadValue(ty, result, load)
  of tySequence:
    let seqTy = g.llSeqPayloadType(typ)

    # bug #26519: evaluate the element values into temporaries *before* the
    # payload is allocated. If an element raises while being evaluated (e.g. a
    # bounds check), the payload does not exist yet and so cannot leak. The C
    # backend sidesteps this by handing the partially-built sequence back to
    # its caller through the `nimErr_` model; nlvm uses real exceptions, where
    # an unwinding call would otherwise orphan the eagerly allocated payload.
    var hoisted: seq[LLValue] = @[]
    if optSeqDestructors in g.config.globalOptions and g.loadAssignment(typ.elemType):
      for i in 0 ..< n.len:
        let tv = g.genNode(n[i], true)
        hoisted.add LLValue(v: tv.v, lode: n[i], storage: OnStack, temp: true)

    let tmp = LLValue(v: g.localAlloca(typ, g.nn("bracket", n)), storage: OnStack)

    if optSeqDestructors in g.config.globalOptions:
      let
        elemTy = g.llStorageType(typ.elemType)
        dl = g.m.getModuleDataLayout()

      let s = g.callCompilerProc(
        "newSeqPayload",
        [
          g.constNimInt(n.len),
          g.constNimInt(int dl.aBISizeOfType(elemTy)),
          g.constNimInt(g.getBestAlign(typ.elemType, elemTy)),
        ],
      )
      discard g.buildStore(g.constNimInt(n.len), tmp.v)
      discard g.buildStore(
        s, g.b.buildInboundsGEP2(ty, tmp.v, [g.gep0, g.gep1], g.nn("payload", n))
      )
    else:
      g.buildStoreNull(ty, tmp.v)
      g.genNewSeqAux(tmp, n.typ, g.constNimInt(n.len))
    let tmpl = g.buildLoadValue(tmp.v.getAllocatedType(), tmp)

    for i in 0 ..< n.len:
      let
        gep = g.buildNimSeqDataGEP(seqTy, tmpl, g.constGEPIdx(i))
        bx =
          if i < hoisted.len and hoisted[i].v != nil:
            # the value was already evaluated into a temporary above
            hoisted[i]
          else:
            g.genAsgnNode(n[i], typ.elemType, gep)
      g.genAssignment(gep, bx, typ.elemType, {needToCopy})
    result = tmpl
  else:
    g.config.internalError(n.info, "Unhandled nodebracket kind: " & $typ.kind)

proc genNodeBracketExprArray(g: LLGen, n: PNode, load: bool): LLValue =
  let
    ax = g.genNode(n[0], false)
    bx = g.genNode(n[1], true).v
    typ = n[0].typ.skipTypes(abstractVarRange + abstractPtrs + tyUserTypeClasses)
    ty = g.llType(typ)
    first = g.config.firstOrd(typ)

  assert bx.typeOfX().getTypeKind() == llvm.IntegerTypeKind
  assert typ.kind != tyUncheckedArray

  # GEP indices are signed, so if a char appears here we want to make sure
  # it's zero-extended
  let
    bi = g.buildNimIntCast(bx, g.isUnsigned(n[1].typ))
    fi = g.constNimInt(first)
    b =
      if first != 0:
        g.b.buildSub(bi, fi, g.nn("bra.arr.first", n))
      else:
        bi

  if optBoundsCheck in g.f.options:
    let
      len = g.constNimInt(g.config.lastOrd(typ) - first + 1)
      cond = g.b.buildICmp(llvm.IntUGE, b, len, "bes.bounds")
    if first == 0 and g.config.lastOrd(typ) >= 0:
      g.callRaise(cond, "raiseIndexError2", [bi, len])
    else:
      g.callRaise(cond, "raiseIndexError3", [bi, fi, len])

  if ty.getTypeKind() == llvm.ArrayTypeKind:
    g.maybeLoadValue(
      g.llStorageType(typ.elemType),
      g.b.buildInboundsGEP2(ty, ax, [g.gep0, b], g.nn("bra.arr.geparr", n)),
      load,
    )
  else:
    g.maybeLoadValue(
      ty, g.b.buildInboundsGEP2(ty, ax, [b], g.nn("bra.arr.gep", n)), load
    )

proc genNodeBracketExprUncheckedArray(g: LLGen, n: PNode, load: bool): LLValue =
  let
    ax = g.genNode(n[0], false).v
    bx = g.genNode(n[1], true).v
    typ = n[0].typ.skipTypes(abstractVarRange + abstractPtrs + tyUserTypeClasses)
    ty = g.llType(typ)
    first = g.config.firstOrd(typ)
    # GEP indices are signed, so if a char appears here we want to make sure
    # it's zero-extended
    bi = g.buildNimIntCast(bx, g.isUnsigned(n[1].typ))
    b =
      if first != 0:
        g.b.buildSub(bi, g.constNimInt(first), g.nn("bra.arr.first", n))
      else:
        bi
    gep =
      if ty.getTypeKind == llvm.ArrayTypeKind:
        g.b.buildInboundsGEP2(ty, ax, [g.gep0, b], g.nn("bra.uarr.geparr", n))
      else:
        g.b.buildInboundsGEP2(ty, ax, [b], g.nn("bra.uarr.gesp", n))
  LLValue(v: g.maybeLoadValue(n.typ, gep, load))

proc genNodeBracketExprOpenArray(g: LLGen, n: PNode, load: bool): LLValue =
  let
    ax = g.buildLoadVar(n[0].typ, g.genNode(n[0], false).v)
    elemTy = g.llStorageType(n[0].typ.elemType)
    px = LLValue(v: g.buildLoad2(g.ptrTy, g.buildOpenArrayDataGEP(ax)))
    bx = g.genNode(n[1], true).v
    bi = g.buildNimIntCast(bx, g.isUnsigned(n[1].typ))

  if optBoundsCheck in g.f.options:
    let
      len = g.buildLoad2(g.intTy, g.buildOpenArrayLenGEP(ax))
      cond = g.b.buildICmp(llvm.IntUGE, bi, len, "beoa.bounds")
      len2 = g.b.buildSub(len, g.constNimInt(1), "")
    g.callRaise(cond, "raiseIndexError2", [bi, len2])

  g.maybeLoadValue(
    elemTy, g.b.buildInboundsGEP2(elemTy, px, [bi], g.nn("beoa.gep", n)), load
  )

proc genNodeBracketExprSeq(
    g: LLGen, n: PNode, load: bool, prepareMutation: bool
): LLValue =
  let
    prepareMutation =
      prepareMutation and n[0].typ.skipTypes(abstractVarRange).kind == tyString and
      optSeqDestructors in g.config.globalOptions

    # Evaluate the index before the sequence: the index expression may grow
    # the sequence (reallocating its payload), so the base must be read only
    # afterwards - the order the C backend emits.
    bx = g.genNode(n[1], true).v
    bi = g.buildNimIntCast(bx, g.isUnsigned(n[1].typ))

    axp = g.genNode(n[0], not prepareMutation)
    ax =
      if prepareMutation:
        discard g.callCompilerProc("nimPrepareStrMutationV2", [axp.v])
        g.buildLoadValue(g.llType(n[0].typ), axp)
      else:
        axp
    seqTy = g.llSeqPayloadType(n[0].typ)
  if optBoundsCheck in g.f.options:
    let
      len = g.loadNimSeqLen(ax.v)
      cond = g.b.buildICmp(llvm.IntUGE, bi, len, "bes.bounds")
      len2 = g.b.buildSub(len, g.constNimInt(1), "")
    g.callRaise(cond, "raiseIndexError2", [bi, len2])

  g.maybeLoadValue(n.typ, g.buildNimSeqDataGEP(seqTy, ax, bi), load)

proc genNodeBracketExprCString(g: LLGen, n: PNode, load: bool): LLValue =
  let
    ax = g.genNode(n[0], true)
    bx = g.genNode(n[1], true).v
    bi = g.buildNimIntCast(bx, g.isUnsigned(n[1].typ))
    ty = g.llType(n.typ) # n.typ can be var (!)

  g.maybeLoadValue(
    ty,
    g.b.buildInboundsGEP2(g.primitives[tyChar], ax, [bi], g.nn("bra.cstr.gep", n)),
    load,
  )

proc genNodeBracketExprTuple(g: LLGen, n: PNode, load: bool): LLValue =
  var
    ax = g.genNode(n[0], false)
    bx = g.genNode(n[1], true).v
    ty = g.llType(n[0].typ.skipTypes(abstractVar))

  if bx.typeOfX().getIntTypeWidth() != 32.cuint:
    bx = g.buildTruncOrExt(bx, llvm.int32TypeInContext(g.lc), g.isUnsigned(n[1].typ))

  g.maybeLoadValue(
    g.llStorageType(n.typ),
    g.b.buildInBoundsGEP2(ty, ax, [g.gep0, bx], g.nn("bra.tup.gep", n)),
    load,
  )

proc genNodeBracketExpr(g: LLGen, n: PNode, load, prepareMutation: bool): LLValue =
  var typ = skipTypes(n[0].typ, abstractVarRange + tyUserTypeClasses)
  if typ.kind in {tyRef, tyPtr}:
    typ = typ.elementType.skipTypes(abstractVarRange)
  case typ.kind
  of tyArray:
    g.genNodeBracketExprArray(n, load)
  of tyUncheckedArray:
    g.genNodeBracketExprUncheckedArray(n, load)
  of tyOpenArray, tyVarargs:
    g.genNodeBracketExprOpenArray(n, load)
  of tySequence, tyString:
    g.genNodeBracketExprSeq(n, load, prepareMutation)
  of tyCString:
    g.genNodeBracketExprCString(n, load)
  of tyTuple:
    g.genNodeBracketExprTuple(n, load)
  else:
    g.config.internalError(n.info, "Unhandled nodebracketexpr kind: " & $typ.kind)
    LLValue()

proc genNodeDotExpr(g: LLGen, n: PNode, load: bool): LLValue =
  p("genDotExpr", n[1].sym, g.depth + 1)
  let
    v = g.genNode(n[0], false)
    typ = skipTypes(n[0].typ, abstractInstOwned + tyUserTypeClasses)
    gep = g.toGEP(v.v, g.fieldIndex(typ, n[1].sym), "dot")

  LLValue(v: g.maybeLoadValue(n.typ, gep, load), storage: v.storage)

proc genNodeCheckedField(g: LLGen, n: PNode, load: bool): LLValue =
  if optFieldCheck in g.config.options:
    let
      v = g.genNode(n[0][0], false)
      typ = skipTypes(n[0][0].typ, abstractInstOwned + tyUserTypeClasses)
      gep = g.toGEP(v.v, g.fieldIndex(typ, n[0][1].sym), "dot")

    g.genFieldCheck(n, v, n[0][1].sym)
    LLValue(v: g.maybeLoadValue(n[0].typ, gep, load), storage: v.storage)
  else:
    g.genNode(n[0], load)

proc genNodeDeref(g: LLGen, n: PNode, load: bool): LLValue =
  let v = g.genNode(n[0], true)

  var typ = n[0].typ
  if typ.kind in {tyUserTypeClass, tyUserTypeClassInst} and typ.isResolvedUserTypeClass:
    typ = typ.elementType
  typ = typ.skipTypes(abstractInstOwned)
  let storage =
    case typ.kind
    of tyRef:
      OnHeap
    of tyPtr, tyVar, tyLent:
      OnUnknown
    else:
      g.config.internalError(n.info, "deref " & $n[0].typ.kind)
      OnUnknown

  # The location's origin node is the deref node itself, not the node being
  # dereferenced: alias analysis (e.g. the object constructor reverse check,
  # bug #26687) keys off the deref, mirroring the C backend's genDeref which
  # fills the destination with `putIntoDest(p, d, e, ...)`.
  LLValue(v: g.maybeLoadValue(n.typ, v.v, load), lode: n, storage: storage)

proc genNodeIfExpr(g: LLGen, n: PNode, load: bool): LLValue =
  # Sometimes an nkIfStmt appears in the ast even though it looks more like
  # an expression (see tcasestmt with an if in a case else).. it won't have
  # a type of its own so we'll have to cheat..
  let
    typ = n.deepTyp
    v =
      LLValue(v: g.localAlloca(typ, g.nn("ifx.res", n), init = true), storage: OnStack)
    iend = g.b.appendBasicBlockInContext(g.lc, g.nn("ifx.end", n))

  for i in 0 ..< n.len:
    let s = n[i]

    if s.len == 1:
      # else branch
      discard g.f.startBlock(n, nil)
      # branches might lack return value if they exit instead (quit?)
      if not typ.isEmptyType() and not s[0].typ.isEmptyType():
        let bx = g.genAsgnNode(s[0], typ, v)
        g.genAssignment(v, bx, typ, {needToCopy})
      else:
        g.genNode(s[0])
      g.f.endBlock()

      discard g.b.buildBr(iend)
    else:
      let cond = g.buildI1(g.genNode(s[0], true).v)

      let
        itrue = g.b.appendBasicBlockInContext(g.lc, g.nn("ifx.true", n))
        ifalse = g.b.appendBasicBlockInContext(g.lc, g.nn("ifx.false", n))

      discard g.b.buildCondBr(cond, itrue, ifalse)

      g.b.positionBuilderAtEnd(itrue)
      discard g.f.startBlock(n, nil)
      # branches might lack return value if they exit instead (quit?)
      if not typ.isEmptyType() and not s[1].typ.isEmptyType():
        let bx = g.genAsgnNode(s[1], typ, v)
        g.genAssignment(v, bx, typ, {needToCopy})
      else:
        g.genNode(s[1])
      g.f.endBlock()

      discard g.b.buildBr(iend)

      g.b.positionAndMoveToEnd(ifalse)

  if n[n.len - 1].len != 1:
    discard g.b.buildBr(iend)

  g.b.positionAndMoveToEnd(iend)

  g.maybeLoadValue(typ, v, load)

proc genNodeLambda(g: LLGen, n: PNode): LLValue =
  let sym = n[namePos].sym
  g.genFunctionWithBody(sym)

proc genNodeConv(g: LLGen, n: PNode, load: bool): LLValue =
  let
    v = g.genNode(n[1], load)
    vt = v.v.typeOfX()
    nt =
      if load:
        g.llType(n.typ)
      else:
        g.ptrTy #  llvm.pointerType(g.llType(n.typ))
    vtk = vt.getTypeKind()
    ntk = nt.getTypeKind()
    vtyp = skipTypes(n[1].typ, abstractRange)
    ntyp = skipTypes(n.typ, abstractRange + {tyOwned})

  if vt == nt:
    v
  elif vtk == llvm.IntegerTypeKind and ntk == llvm.IntegerTypeKind:
    LLValue(
      v:
        if ntyp.kind == tyBool:
          g.buildTruncOrExt(
            g.b.buildICmp(
              llvm.IntNE, v.v, v.v.typeOfX().constNull(), g.nn("conv.bool", n)
            ),
            nt,
            true,
          )
        else:
          g.buildTruncOrExt(v.v, nt, n[1].typ)
    )
  elif vtk in {llvm.HalfTypeKind .. llvm.PPC_FP128TypeKind} and
      ntk == llvm.IntegerTypeKind:
    LLValue(
      v:
        if ntyp.kind == tyBool:
          g.buildTruncOrExt(
            g.b.buildFCmp(
              llvm.RealUNE, v.v, v.v.typeOfX().constNull(), g.nn("conv.bool", n)
            ),
            nt,
            true,
          )
        elif ntyp.kind in {tyUInt .. tyUInt64}:
          g.b.buildFPToUI(v.v, nt, g.nn("conv.fptoui", n))
        else:
          g.b.buildFPToSI(v.v, nt, g.nn("conv.fptosi", n))
    )
  elif vtk == llvm.IntegerTypeKind and
      ntk in {llvm.HalfTypeKind .. llvm.PPC_FP128TypeKind}:
    LLValue(
      v:
        if vtyp.kind in {tyUInt .. tyUInt64}:
          g.b.buildUIToFP(v.v, nt, g.nn("conv.uitofp", n))
        else:
          g.b.buildSIToFP(v.v, nt, g.nn("conv.sitofp", n))
    )
  elif vtk == llvm.FloatTypeKind and ntk == llvm.DoubleTypeKind:
    LLValue(v: g.b.buildFPExt(v.v, nt, g.nn("conv.fd", n)))
  elif n.typ.kind == tyProc and ntk == llvm.PointerTypeKind or nt == g.llClosureType():
    LLValue(v: g.b.buildBitCast(v.v, g.ptrTy, g.nn("conv.proc", n)))
  elif vtk == llvm.DoubleTypeKind and ntk == llvm.FloatTypeKind:
    LLValue(v: g.b.buildFPTrunc(v.v, nt, g.nn("conv.df", n)))
  elif vtyp.kind == tyArray and ntyp.kind == tyArray:
    v
  else:
    g.config.internalError(
      n.info,
      "Unhandled conversion: " & $vt & " " & $nt & " " & $n[1].typ.kind & " " &
        $n.typ.kind,
    )
    LLValue()

proc genNodeCast(g: LLGen, n: PNode, load: bool): LLValue =
  let
    ntyp = n.typ.skipTypes(abstractRange + {tyOwned})
    vtyp = n[1].typ.skipTypes(abstractRange)

  if vtyp.skipTypes(abstractVar).kind in {tyVar, tyLent}:
    if ntyp.kind != tyPtr:
      g.config.internalError(
        n.info, "Unsupported cast: " & $vtyp.kind & " -> " & $ntyp.kind
      )

    let
      sx = g.genNode(n[1], false).v
      s = g.buildLoadVar(vtyp, sx)

    LLValue(v: g.maybeLoadValue(g.ptrTy, g.buildOpenArrayDataGEP(s), load), lode: n[1])
  else:
    let
      v = g.genNode(n[1], load).v
      vt = g.llType(vtyp)
      vtk = vt.getTypeKind()
      nt = g.llType(n.typ)
      ntk = nt.getTypeKind()
      nx =
        if vt == nt:
          v
        elif ntyp.kind == tyBool and vtk == llvm.IntegerTypeKind:
          # cast to bool tests nonzero, it is not a truncation to the low bit
          g.b.buildICmp(llvm.IntNE, v, v.typeOfX().constNull(), g.nn("cast.bool", n))
        elif ntyp.kind == tyBool and vtk in llvm.HalfTypeKind .. llvm.PPC_FP128TypeKind:
          g.b.buildFCmp(llvm.RealUNE, v, v.typeOfX().constNull(), g.nn("cast.bool", n))
        elif vtk == llvm.PointerTypeKind and ntk == llvm.IntegerTypeKind:
          g.b.buildPtrToInt(v, nt, g.nn("cast.pi", n))
        elif vtk == llvm.IntegerTypeKind and ntk == llvm.PointerTypeKind:
          g.b.buildIntToPtr(v, nt, g.nn("cast.ip", n))
        elif vtk == llvm.IntegerTypeKind and ntk == llvm.IntegerTypeKind:
          g.buildTruncOrExt(v, nt, vtyp)
        elif vtk == llvm.PointerTypeKind and ntk == llvm.PointerTypeKind:
          v
        else:
          let
            dl = g.m.getModuleDataLayout()
            vsize = dl.aBISizeOfType(vt)
            nsize = dl.aBISizeOfType(nt)
            # Allocate a buffer with the right alignment for the target type
            nx = g.localAlloca(n.typ, g.nn("cast.nx", n))
          # v is a loaded value or pointer depending on load parameter
          if load:
            # v is a loaded value - store it into temp. Deliberately the
            # untyped store: this branch is a bit reinterpret (e.g.
            # double -> uint64), and with opaque pointers storing the
            # value through the temp alloca and loading it back as the
            # destination type reinterprets the bits. A typed store's
            # preCast would convert numerically instead (fptoui etc.).
            discard g.buildStore(v, nx)
          else:
            # v is a pointer to the source - use memcpy
            g.callMemcpy(nx, v, g.constNimInt(vsize.int))

          # Zero only the bytes that extend past the source size to handle casts
          # where dest is larger than src
          if nsize > vsize:
            let
              extraSize = (nsize - vsize).int
              offsetAddr = g.b.buildInboundsGEP2(
                llvm.arrayType(g.primitives[tyUInt8], nsize.cuint),
                nx,
                [g.gep0, g.constNimInt(vsize.int)],
                g.nn("cast.nx.voffset", n),
              )
            discard
              g.b.buildMemSet(offsetAddr, g.constInt8(0), g.constNimInt(extraSize), 1)

          g.maybeLoadValue(n.typ, nx, load)

    LLValue(v: nx, lode: n[1])

proc genNodeAddr(g: LLGen, n: PNode): LLValue =
  g.genNode(n[0], false)

proc genNodeObjDownConv(g: LLGen, n: PNode, load: bool): LLValue =
  g.genNode(n[0], load)

proc genNodeObjUpConv(g: LLGen, n: PNode, load: bool): LLValue =
  let
    ax = g.genNode(n[0], false)
    destTyp = n.typ.skipTypes(abstractPtrs)

  if optObjCheck in g.f.options and not isObjLackingTypeField(destTyp):
    var
      r = ax
      nilCheck: LLValue
      t = n[0].typ.skipTypes(abstractInst)
    while t.kind in {tyVar, tyLent, tyPtr, tyRef}:
      r = g.buildLoadValue(g.llType(t), r)
      if t.kind notin {tyVar, tyLent}:
        nilCheck = r
      t = t.last().skipTypes(abstractInst)

    let
      cond =
        if not nilCheck.v.isNil():
          let notObj = g.withNotNilOrNull(nilCheck.v, g.int1Ty()):
            let isObj = g.buildI1(g.callIsObj(r.v, destTyp))
            g.b.buildNot(isObj, g.nn("not", n))
          g.b.buildNot(notObj, g.nn("cond", n))
        else:
          g.buildI1(g.callIsObj(r.v, destTyp))

      bad = g.b.appendBasicBlockInContext(g.lc, g.nn("upconv.bad", n))
      ok = g.b.appendBasicBlockInContext(g.lc, g.nn("upconv.ok", n))

    discard g.b.buildCondBr(cond, ok, bad)

    g.b.positionBuilderAtEnd(bad)
    discard g.callCompilerProc("raiseObjectConversionError", [], noReturn = true)

    g.b.positionBuilderAtEnd(ok)

  g.maybeLoadValue(g.llType(n.typ), ax, load)

proc genNodeChckRange(g: LLGen, n: PNode, load: bool): LLValue =
  let
    ax = g.genNode(n[0], load) # Always generate the value to perform range check
    n0t = n[0].typ.skipTypes(abstractVarRange)
    dest = skipTypes(n.typ, abstractVar)
    axl =
      if not load:
        g.buildLoadValue(n0t, ax).v
      else:
        ax.v

  if optRangeCheck in g.f.options and dest.kind notin {tyUInt .. tyUInt64}:
    let
      bx = g.genNode(n[1], true).v
      cx = g.genNode(n[2], true).v
    # Match the C backend (ccgexprs.genRangeChck): the unsigned
    # upper-bound-only check applies only when the source type itself
    # is `uint`/`uint64`. A distinct type (e.g. `SocketHandle` =
    # `distinct uint`) falls through to the signed two-bound check
    # below, which reinterprets the bits as signed -- so
    # `INVALID_SOCKET.AsyncFD` (`not 0'u64` -> `distinct int`) passes,
    # as it does with the C backend. Using the distinct-stripped
    # `n0t` here made every such conversion fail (and, before that,
    # the bound was truncated to the source width).
    if n[0].typ.kind in {tyUInt, tyUInt64}:
      let
        a = g.buildTruncOrExt(axl, g.primitives[tyUInt64], n[0].typ)
        # both operands must share a type: `a` is widened to uint64, so the
        # upper bound has to be widened to uint64 as well. Using the value's
        # native type here produced `icmp ugt i64, i32` when the source was a
        # 32-bit `uint` (e.g. wasm32), tripping ICmpInst::AssertOK.
        c = g.buildTruncOrExt(cx, g.primitives[tyUInt64], n[2].typ)
        cmp = g.b.buildICmp(llvm.IntUGT, a, c, g.nn("rng.ugt"))
      g.callRaise(cmp, "raiseRangeErrorNoArgs")
    else:
      case skipTypes(n.typ, abstractVarRange).kind
      of tyUInt .. tyUInt64, tyChar:
        let
          a = g.buildTruncOrExt(axl, g.primitives[tyUInt64], n[0].typ)
          b = g.buildTruncOrExt(bx, g.primitives[tyUInt64], n[1].typ)
          c = g.buildTruncOrExt(cx, g.primitives[tyUInt64], n[2].typ)
          lt = g.b.buildICmp(llvm.IntULT, a, b, g.nn("rng.b"))
          gt = g.b.buildICmp(llvm.IntUGT, a, c, g.nn("rng.c"))
          both = g.b.buildOr(lt, gt, g.nn("rng.or"))
        g.callRaise(both, "raiseRangeErrorU", [a, b, c])
      of tyFloat .. tyFloat128:
        let
          a = g.preCast(n0t.isUnsigned, axl, getSysType(g.graph, n.info, tyFloat64))
          b = g.b.buildFPExt(bx, g.primitives[tyFloat64], g.nn("rng.bx", bx))
          c = g.b.buildFPExt(cx, g.primitives[tyFloat64], g.nn("rng.cx", cx))
          lt = g.b.buildFCmp(llvm.RealULT, a, b, g.nn("rng.b"))
          gt = g.b.buildFCmp(llvm.RealUGT, a, c, g.nn("rng.c"))
          both = g.b.buildOr(lt, gt, g.nn("rng.or"))
        g.callRaise(both, "raiseRangeErrorF", [a, b, c])
      else:
        let
          a = g.buildTruncOrExt(axl, g.primitives[tyInt64], n[0].typ)
          b = g.buildTruncOrExt(bx, g.primitives[tyInt64], n[1].typ)
          c = g.buildTruncOrExt(cx, g.primitives[tyInt64], n[2].typ)
          lt = g.b.buildICmp(llvm.IntSLT, a, b, g.nn("rng.b"))
          gt = g.b.buildICmp(llvm.IntSGT, a, c, g.nn("rng.c"))
          both = g.b.buildOr(lt, gt, g.nn("rng.or"))
        g.callRaise(both, "raiseRangeErrorI", [a, b, c])
  let destTy = g.llType(dest)

  if destTy == ax.v.typeOfX():
    ax
  else:
    # A bool target is a truthiness test, not a low-bit truncation
    let conv =
      if isBoolType(dest):
        g.buildI1(axl)
      else:
        g.buildTruncOrExt(axl, destTy, g.isUnsigned(n0t))
    if load:
      LLValue(v: conv, lode: ax.lode, storage: OnStack)
    else:
      let res = LLValue(
        v: g.localAlloca(dest, g.nn("chck.res", n)), lode: ax.lode, storage: OnStack
      )
      discard g.buildStore(dest, conv, res.v)
      res

proc genNodeStringToCString(g: LLGen, n: PNode): LLValue =
  let
    ax = g.genNode(n[0], true)
    cstr = g.callCompilerProc("nimToCStringConv", [ax.v])
  LLValue(v: cstr, lode: ax.lode, storage: ax.storage)

proc genNodeAsgn(g: LLGen, n: PNode) =
  g.genAsgn(n, false)

proc genNodeFastAsgn(g: LLGen, n: PNode) =
  g.genAsgn(n, g.f != g.init)

proc genNodeProcDef(g: LLGen, n: PNode) =
  if n.sons[genericParamsPos].kind != nkEmpty:
    return

  let s = n.sons[namePos].sym

  if s.typ == nil:
    return
  if sfBorrow in s.flags:
    return
  if s.skipGenericOwner.kind != skModule or sfCompileTime in s.flags:
    return
  if g.graph.getBody(s).kind == nkEmpty and lfDynamicLib notin s.loc.flags:
    return
  # Procs with untyped params (macros/templates in disguise) are expanded at
  # compile time and must not be code-generated
  if s.typ != nil and (1 ..< s.typ.len).anyIt(s.typ[it].kind == tyUntyped):
    return

  if ({sfExportc, sfCompilerProc} * s.flags == {sfExportc}) or
      (sfExportc in s.flags and lfExportLib in s.loc.flags) or (s.kind == skMethod):
    g.forwardedProcs.add s

proc genNodeIfStmt(g: LLGen, n: PNode): LLValue =
  # TODO Single scope enough?
  discard g.f.startBlock(n, nil)
  var iend: llvm.BasicBlockRef
  for i in 0 ..< n.len:
    let s = n[i]

    if s.sons.len == 1:
      # else branch
      discard g.f.startBlock(n, nil)
      g.genNode(s[0])
      g.f.endBlock()

      if g.b.needsTerminator():
        if iend == nil:
          iend = g.b.appendBasicBlockInContext(g.lc, g.nn("if.end", n))
        discard g.b.buildBr(iend)
    else:
      let cond = g.buildI1(g.genNode(s[0], true).v)

      let
        itrue = g.b.appendBasicBlockInContext(g.lc, g.nn("if.true", n))
        ifalse = g.b.appendBasicBlockInContext(g.lc, g.nn("if.false", n))

      discard g.b.buildCondBr(cond, itrue, ifalse)

      g.b.positionBuilderAtEnd(itrue)
      discard g.f.startBlock(n, nil)
      g.genNode(s[1])
      g.f.endBlock()

      if g.b.needsTerminator():
        if iend == nil:
          iend = g.b.appendBasicBlockInContext(g.lc, g.nn("if.end", n))
        discard g.b.buildBr(iend)

      g.b.positionAndMoveToEnd(ifalse)

  if iend != nil:
    if n[n.len - 1].len != 1:
      discard g.b.buildBr(iend)
    g.b.positionAndMoveToEnd(iend)
  discard g.f.endBlock()

proc genNodeWhenStmt(g: LLGen, n: PNode, load: bool): LLValue =
  g.genNode(n[1][0], load)

proc genNodeWhileStmt(g: LLGen, n: PNode) =
  inc(g.f.withinLoop)

  preserve(g.f.breakIdx):
    let
      wcmp = g.b.appendBasicBlockInContext(g.lc, g.nn("while.cmp", n))
      wtrue = g.b.appendBasicBlockInContext(g.lc, g.nn("while.true", n))
      wfalse = g.b.appendBasicBlockInContext(g.lc, g.nn("while.false", n))

    # jump to comparison
    discard g.b.buildBr(wcmp)

    # generate condition expression in cmp block
    g.b.positionBuilderAtEnd(wcmp)
    let cond = g.buildI1(g.genNode(n[0], true).v)

    discard g.b.buildCondBr(cond, wtrue, wfalse)

    # loop body
    g.b.positionBuilderAtEnd(wtrue)
    g.f.breakIdx = g.f.startBlock(n, wfalse)
    g.f.blocks[g.f.breakIdx].isLoop = true
    g.genNode(n[1])
    g.f.endBlock()

    # back to comparison
    discard g.b.buildBr(wcmp)

    # continue at the end
    g.b.positionAndMoveToEnd(wfalse)

  dec(g.f.withinLoop)

proc genNodeCaseStmt(g: LLGen, n: PNode, load: bool): LLValue =
  let
    underlying = skipTypes(n[0].typ, abstractVarRange).kind
    typ = n.typ
    ax = g.genNode(n[0], true).v
    u = g.isUnsigned(n[0].typ)

  let caseend = g.b.appendBasicBlockInContext(g.lc, g.nn("case.end", n))

  if not typ.isEmptyType():
    result =
      LLValue(v: g.localAlloca(typ, g.nn("case.res", n), init = true), storage: OnStack)

  for i in 1 ..< n.len:
    let s = n[i]
    p("genNodeCaseStmt", s, g.depth)

    let isLast = i == n.len - 1

    let cur = g.b.getInsertBlock()

    let lbl =
      if s.kind == nkElse:
        "case.else"
      else:
        "case.of." & $i
    let casedo = g.b.appendBasicBlockInContext(g.lc, g.nn(lbl & ".do", n))

    let next =
      if isLast:
        caseend
      elif n[i + 1].kind == nkElse:
        g.b.appendBasicBlockInContext(g.lc, g.nn("case.else", n))
      else:
        g.b.appendBasicBlockInContext(g.lc, g.nn("case.of." & $(i + 1), n))

    discard g.f.startBlock(n, caseend)
    g.b.positionBuilderAtEnd(casedo)
    # branches might not have a return value if they exit instead (quit?)
    if result.v != nil and not s.lastSon.typ.isEmptyType():
      let bx = g.genAsgnNode(s.lastSon, typ, result)
      g.genAssignment(result, bx, typ, {needToCopy})
    else:
      g.genNode(s.lastSon)

    g.b.buildBrFallthrough(caseend)

    g.b.positionBuilderAtEnd(cur)

    case s.kind
    of nkOfBranch:
      # sons here is a list of candidates to match against, which may
      # be values or ranges, except the last one which is the action
      for j in 0 .. s.len - 2:
        let isLast2 = j == s.len - 2
        let cond = s[j]
        if cond.kind == nkRange:
          let
            bx = g.genNode(cond.sons[0], true).v
            cx = g.genNode(cond.sons[1], true).v
            # Normalise bounds to ax's width, as the non-range branch
            # below does (ax may be a lazy i8 bool load, bounds i1)
            b = g.buildTruncOrExt(bx, ax.typeOfX(), cond.sons[0].typ)
            c = g.buildTruncOrExt(cx, ax.typeOfX(), cond.sons[1].typ)
            ub = if u: llvm.IntUGE else: llvm.IntSGE
            cmpb = g.b.buildICmp(ub, ax, b, g.nn("case.cmpb", n))
            uc = if u: llvm.IntULE else: llvm.IntSLE
            cmpc = g.b.buildICmp(uc, ax, c, g.nn("case.cmpc", n))
            cmp = g.buildI1(g.b.buildAnd(cmpb, cmpc, g.nn("case.cmp", n)))

          let casenext =
            if isLast2:
              next
            else:
              g.b.appendBasicBlockInContext(g.lc, g.nn(lbl & ".or." & $j, n))
          discard g.b.buildCondBr(cmp, casedo, casenext)

          g.b.positionBuilderAtEnd(casenext)
        else:
          let bx = g.genNode(cond, true).v

          var cmp: llvm.ValueRef
          case underlying
          of tyString:
            cmp = g.buildI1(g.callCompilerProc("eqStrings", [ax, bx]))
          of tyFloat, tyFloat32, tyFloat64, tyFloat128:
            # TODO weirdly, Nim allows variant objects predicated on a float(!)
            #      not implemented for ranges, todo..
            let b = g.buildTruncOrExt(bx, ax.typeOfX(), cond.typ)
            cmp = g.buildI1(g.b.buildFCmp(llvm.RealOEQ, ax, b, g.nn("case.cmp", n)))
          else:
            let b = g.buildTruncOrExt(bx, ax.typeOfX(), cond.typ)
            cmp = g.buildI1(g.b.buildICmp(llvm.IntEQ, ax, b, g.nn("case.cmp", n)))
          let casenext =
            if isLast2:
              next
            else:
              g.b.appendBasicBlockInContext(g.lc, g.nn(lbl & ".or." & $j, n))
          discard g.b.buildCondBr(cmp, casedo, casenext)

          g.b.positionBuilderAtEnd(casenext)

        # Moving block is not necessary but makes generated code easier
        # to follow, placing action just after conditions
        if not isLast2:
          g.b.getInsertBlock().moveBasicBlockBefore(casedo)

      # it's actually possible to have a case without condition!
      if s.len < 2:
        discard g.b.buildBr(next)
        g.b.positionBuilderAtEnd(next)
    of nkElse:
      discard g.b.buildBr(casedo)
    else:
      g.config.internalError(s.info, "Unexpected case kind " & $s.kind)
    g.f.endBlock()

  g.b.positionAndMoveToEnd(caseend)

  if g.b.getInsertBlock().getBasicBlockParent().getLastBasicBlock() != caseend:
    caseend.moveBasicBlockAfter(
      g.b.getInsertBlock().getBasicBlockParent().getLastBasicBlock()
    )

  if not typ.isEmptyType():
    result = g.maybeLoadValue(typ, result, load and result.v != nil)

proc genNodeConstDef(g: LLGen, n: PNode) =
  # we emit these on demand!
  discard

proc getPersonalityFn(g: LLGen): ValueRef =
  if g.personalityFn.isNil:
    # On Windows targets the exception table (.xdata) handler is invoked by the
    # OS with the SEH handler ABI, so we register a thin wrapper that bridges to
    # libunwind's `_GCC_specific_handler` (which in turn calls the Itanium
    # personality). Everywhere else libunwind drives the unwind and calls the
    # Itanium personality directly.
    let persName =
      if g.config.target.targetOS == osWindows:
        "nlvmSEHHandler"
      else:
        "nlvmEHPersonality"
    let sym = g.graph.getCompilerProc(persName)
    if sym == nil:
      g.config.internalError("compiler proc not found: " & persName)

    g.personalityFn = g.genFunctionWithBody(sym).v

  g.personalityFn

proc getLandingPadTy(g: LLGen): TypeRef =
  if g.landingPadTy.isNil:
    g.landingPadTy = g.lc.structCreateNamed(g.nn("landingPadTy"))
    g.landingPadTy.structSetBody([g.ptrTy, g.lc.int32TypeInContext()], false)

  g.landingPadTy

proc getWasmPersonality(g: LLGen): ValueRef =
  # The personality is only name-classified by WasmEHPrepare (it must be
  # `__gxx_wasm_personality_v0`); with a catch-all `catchpad [null]` it is never
  # actually called, so this is just a declaration.
  if g.wasmPersonalityFn.isNil:
    g.wasmPersonalityFn = g.m.getOrInsertFunction(
      "__gxx_wasm_personality_v0", llvm.functionType(g.int32Ty, [g.ptrTy])
    )
  g.wasmPersonalityFn

proc getWasmGetException(g: LLGen): ValueRef =
  # Rewritten to `llvm.wasm.catch` by WasmEHPrepare; returns the exception
  # pointer for the current catchpad.
  if g.wasmGetExceptionFn.isNil:
    let tokenTy = g.lc.tokenTypeInContext()
    g.wasmGetExceptionFn = g.m.getOrInsertFunction(
      "llvm.wasm.get.exception", llvm.functionType(g.ptrTy, [tokenTy])
    )
  g.wasmGetExceptionFn

proc setWasmEhFuncAttrs(g: LLGen, f: ValueRef) =
  # A function that contains funclet pads needs the +exception-handling target
  # feature and a personality function (name-classified only, never called).
  f.addFuncAttribute(
    g.lc.createStringAttribute("target-features", "+exception-handling")
  )
  # Setting the personality is idempotent; no need to check (getPersonalityFn()
  # asserts when absent, so avoid calling it here).
  f.setPersonalityFn(g.getWasmPersonality())

proc emitCatchSwitch(
    g: LLGen,
    within: llvm.ValueRef,
    unwind: llvm.BasicBlockRef,
    handler: llvm.BasicBlockRef,
    name: cstring,
): llvm.ValueRef =
  # A funclet catchswitch whose sole handler is `handler` (the catchpad
  # block). `within`/`unwind` are the enclosing catchpad token / unwind
  # destination, or nil at the top level / unwinding to the caller.
  result = g.b.buildCatchSwitch(within, unwind, 1, name)
  addHandler(result, handler)

proc emitCatchPad(g: LLGen, sw: llvm.ValueRef, name: cstring): llvm.ValueRef =
  # A catch-all `catchpad [null]` nested in `sw`; type matching is done in
  # generated code (nlvmCanCatch), not by the personality.
  var catchArgs: array[1, llvm.ValueRef] = [g.nullPtr]
  g.b.buildCatchPad(sw, addr(catchArgs[0]), 1, name)

proc getWasmException(g: LLGen, cpi: llvm.ValueRef, name: cstring): llvm.ValueRef =
  let fn = g.getWasmGetException()
  g.buildCall2(fn.globalGetValueType(), fn, [cpi], name)

# Runtime catch bookkeeping shared by both EH models: the Itanium path passes
# the landingpad's landed pointer, the wasm path the llvm.wasm.get.exception
# result; both end up as the exception pointer `nlvmBeginCatch` expects.
proc beginCatch(g: LLGen, exn: llvm.ValueRef) =
  discard g.callCompilerProc("nlvmBeginCatch", [exn], noInvoke = true)

proc endCatch(g: LLGen) =
  discard g.callCompilerProc("nlvmEndCatch", [], noInvoke = true)

proc reraise(g: LLGen) =
  discard g.callCompilerProc("nlvmReraise", [], noReturn = true)

proc exceptBranchTypes(ni: PNode): seq[PType] =
  ## Types of a typed `except T1, T2 as e` branch (its body is `ni[^1]`).
  ## A bare `except:` (len == 1) has none.
  if ni.len > 1:
    for j in 0 .. ni.len - 2:
      result.add(
        if ni[j].isInfixAs():
          ni[j][1].typ
        else:
          ni[j].typ
      )

proc nearestBodyTryPad(g: LLGen, start = -2): llvm.BasicBlockRef =
  ## Unwind destination of the nearest enclosing try that is in its *body*
  ## (not `inExcept`), scanning outward from `start` (default `-2`: the top
  ## of the stack; `-1` is a valid explicit start meaning "skip the top").
  ## Handlers are skipped: re-entering a handler that is already running is
  ## wrong. Returns nil when no such try exists (unwind to the caller) or
  ## its pad is not yet known. On the wasm path this is the enclosing try's
  ## catch dispatch; on the Itanium path its tryPad.
  let hi = if start == -2: g.f.nestedTryStmts.high else: start
  for i in countdown(hi, 0):
    if not g.f.nestedTryStmts[i].inExcept and g.f.nestedTryStmts[i].tryPad != nil:
      return g.f.nestedTryStmts[i].tryPad
  nil

proc nearestBodyTryCmps(g: LLGen): llvm.BasicBlockRef =
  ## Type-comparison block of the nearest enclosing try in its body
  ## (Itanium path only), or the function resume block when there is none.
  result = g.f.resumeBlock
  for i in countdown(g.f.nestedTryStmts.high, 0):
    if not g.f.nestedTryStmts[i].inExcept:
      result = g.f.nestedTryStmts[i].cmps
      break

proc genTryResult(g: LLGen, n: PNode, typ: PType, result: var LLValue) =
  ## Generate a try body / handler body, assigning its value to the try's
  ## result slot when the try has a type. Shared by both EH lowerings.
  if result.v != nil and not typ.isEmptyType():
    let bx = g.genAsgnNode(n, typ, result)
    g.genAssignment(result, bx, typ, {needToCopy})
  else:
    g.genNode(n)

proc genFinalizer(g: LLGen, fin: PNode) =
  ## Generate a `finally` body (an nkFinally node) in its own block.
  discard g.f.startBlock(nil, nil)
  g.genNode(fin[0])
  g.f.endBlock()

proc genFinalizerInFin(g: LLGen, fin: PNode) =
  ## `genFinalizer` with `inFin` set on the innermost try entry, so
  ## control-flow escapes inside it (return/break/raise) don't re-run it.
  g.f.nestedTryStmts[^1].inFin = true
  g.genFinalizer(fin)
  g.f.nestedTryStmts[^1].inFin = false

proc finNode(n: PNode): PNode =
  assert n.kind in {nkTryStmt, nkHiddenTryStmt}, $n.kind
  if n[^1].kind == nkFinally:
    n[^1]
  else:
    nil

proc genLandingPad(
    g: LLGen, v: PNode, inExc: bool, cmps: llvm.BasicBlockRef
): llvm.BasicBlockRef =
  let pad =
    g.b.appendBasicBlockInContext(g.lc, g.nn(if inExc: "try.excPad" else: "try.pad", v))

  g.withBlock(pad):
    let landing = g.b.buildLandingPad(
      g.getLandingPadTy(),
      g.getPersonalityFn(),
      0,
      g.nn(if inExc: "land.exc" else: "land.try", v),
    )

    var hasCatchAll = false

    template addClauses(nParam: PNode) =
      let n = nParam
      for i in 1 ..< n.len:
        let ni = n[i]
        if ni.kind != nkExceptBranch:
          break

        if ni.len == 1: # `except:`
          hasCatchAll = true
          landing.addClause(g.nullPtr)
        else:
          for etyp in exceptBranchTypes(ni): # `except Type`
            landing.addClause(g.genTypeInfo(etyp))

      if not hasCatchAll:
        let fin = n.finNode
        if fin != nil:
          # If there is no catch-all, we generate a fake one where the finally
          # code can run
          landing.addClause(g.nullPtr)
          hasCatchAll = true

    if inExc:
      landing.setCleanup(llvm.True)
    else:
      addClauses(v)

    # When looking for an exception handler, we match all outer handlers as well
    # until we hit one that is guaranteed to have handled all exceptions - if
    # none of them match, we move on to the resume instruction which tries the
    # next function.

    # TODO skip subtypes if supertype has been caught?
    for entry in reversed(g.f.nestedTryStmts):
      if hasCatchAll:
        break
      if entry.inExcept:
        continue
      addClauses(entry.n)

    if g.f.landingRes == nil:
      g.f.landingRes = g.localAlloca(landing.typeOfX, g.nn("landingRes"))
      g.f.resumeBlock = g.b.appendBasicBlockInContext(g.lc, g.nn("eh.resume"))
      g.withBlock(g.f.resumeBlock):
        let land = g.buildLoad2(g.f.landingRes.getAllocatedType(), g.f.landingRes)
        discard g.b.buildResume(land)

    discard g.buildStore(landing, g.f.landingRes)

    if inExc:
      g.endCatch()
      discard g.b.buildBr(g.nearestBodyTryCmps())
    else:
      discard g.b.buildBr(cmps)

  pad

proc genNodeTryStmtWasm(g: LLGen, n: PNode, load: bool): LLValue =
  let typ = n.deepTyp
  # The funclet pad of the region this try is generated inside (an enclosing
  # try's catchpad/cleanuppad). Nested tries and finally sections must restore
  # this rather than clear it - otherwise calls emitted afterwards in the
  # enclosing region lose their "funclet" operand bundle and get deleted by
  # WinEHPrepare::removeImplausibleInstructions.
  let savedPad = g.f.funcletPad

  if not typ.isEmptyType():
    result = LLValue(v: g.localAlloca(typ, g.nn("try.res", n)), storage: OnStack)
    g.buildStoreNull(result.v.getAllocatedType(), result.v)
    g.genObjectInit(typ, result.v)

  let
    fin = n.finNode
    hasFin = fin != nil
    hasExcept = (1 ..< n.len).anyIt(n[it].kind == nkExceptBranch)

  # The parent pad for our catchswitch: the funclet region we're currently
  # generating inside (an enclosing try's catchpad), or nil at top level.
  # Keying this off the innermost nested-try entry's `inExcept` flag is wrong:
  # an except handler's body is wrapped in its own try level, so a try nested
  # inside that handler sees the wrapper entry (inExcept=false) on top of the
  # stack and would emit `within none`. That breaks WinEHPrepare's check that
  # every unwind edge leaving a catch region agrees with its parent
  # catchswitch's unwind dest. g.f.funcletPad is the enclosing catchpad in every
  # such case.
  let withinToken = g.f.funcletPad

  # Where a no-match rethrow / finally-only cleanup continues unwinding.
  # The IR verifier requires that unwind edges leaving a catch region agree
  # with the *parent catchswitch's* unwind dest. Since a top-level catchswitch
  # unwinds to the caller, every catchswitch nested inside a handler must also
  # unwind to the caller - pointing it at the enclosing try's catch dispatch
  # (an edge back *into* the enclosing try region) fails that check and is
  # also semantically wrong: a fresh exception raised inside a handler must
  # propagate outward, not re-enter the handler that is already running.
  # Inside an enclosing try's *body* this try's catch region must unwind to
  # the enclosing try's dispatch, not to the caller: otherwise the enclosing
  # try's dispatch can end up with no predecessors (when this nested try
  # captures every invoke in the enclosing body), its try_table is never
  # emitted, and a rethrow from this catchpad escapes to the top level
  # instead of the enclosing try. Inside an enclosing *handler* the rule
  # above applies, so the scan (which skips handlers) yields nil there.
  # funcletPad is not a reliable signal here: a try generated inside a
  # handler after a catchret escape has it cleared.
  let outerUnwind = g.nearestBodyTryPad()

  # The catch dispatch/pad is needed whenever there are except branches or a
  # finalizer. The finalizer's exception-path copy runs in a catch-all pad: a
  # cleanuppad region cannot be left through a catchret, so a `return`/`break`
  # inside a finally could not be lowered with one - and with except branches
  # present the body unwinds to the catchswitch, leaving a separate cleanuppad
  # orphaned.
  let needsCatchRegion = hasExcept or hasFin

  let
    tryEnd = g.b.appendBasicBlockInContext(g.lc, g.nn("try.end", n))
    catchDispatch =
      if needsCatchRegion:
        g.b.appendBasicBlockInContext(g.lc, g.nn("try.dispatch", n))
      else:
        nil
    catchStart =
      if needsCatchRegion:
        g.b.appendBasicBlockInContext(g.lc, g.nn("try.catch", n))
      else:
        nil

  # Wasm funclet model: create the catchswitch before the body so the invoke
  # unwind target points to the dispatch block (making the catchpad block
  # reachable via exception handling). The DAGToDAG ISel implicitly handles
  # catchswitch BBs. The catchpad is nested in the catchswitch.
  g.setWasmEhFuncAttrs(g.f.f)

  # Save the current block (where the try statement starts) so we can branch
  # to the body block after creating the catchswitch.
  let bodyEntry = g.b.getInsertBlock()

  var catchSwitch: llvm.ValueRef = nil
  if needsCatchRegion:
    g.b.positionAndMoveToEnd(catchDispatch)
    catchSwitch =
      g.emitCatchSwitch(withinToken, outerUnwind, catchStart, g.nn("try.sw", n))

  # The body's unwind target: the catch dispatch block (if any), else the
  # outer region.
  let bodyUnwind = if needsCatchRegion: catchDispatch else: outerUnwind

  g.f.nestedTryStmts.add((n, false, false, bodyUnwind, nil, catchDispatch))

  # Generate the body in a separate block so the invoke instructions are
  # in the body, not in the catchswitch block. Branch from the try entry
  # to the body block.
  let bodyBlock = g.b.appendBasicBlockInContext(g.lc, g.nn("try.body", n))
  g.b.positionBuilderAtEnd(bodyEntry)
  discard g.b.buildBr(bodyBlock)
  g.b.positionBuilderAtEnd(bodyBlock)
  discard g.f.startBlock(nil, nil)
  g.genTryResult(n[0], typ, result)
  g.f.endBlock()

  # Normal path: run the finally (if any) as a plain call, then continue
  if hasFin:
    g.genFinalizerInFin(fin)
  discard g.b.buildBr(tryEnd)

  # After the body, a nested try must no longer catch *this* try's exceptions
  g.f.nestedTryStmts[^1].inExcept = true
  # `excPad` (what `pad` returns while inExcept) must be this try's own
  # catchswitch unwind dest, so invokes out of the handler agree with it:
  # outerUnwind, i.e. the nearest enclosing body try's dispatch, or nil
  # (unwind to caller) at the top level.
  g.f.nestedTryStmts[^1].excPad = outerUnwind

  # The catch region (except branches and the finalizer's exception path)
  if needsCatchRegion:
    # catch.start: a catch-all catchpad nested in the catchswitch;
    # the exception type is matched in the generated IR (nlvmCanCatch)
    g.b.positionAndMoveToEnd(catchStart)
    let cpi = g.emitCatchPad(catchSwitch, g.nn("try.cpi", n))
    g.f.funcletPad = cpi
    let exn = g.getWasmException(cpi, g.nn("wasm.exn", n))

    template emitHandler(bodyNode: PNode) =
      g.beginCatch(exn)
      discard g.f.startBlock(nil, nil)
      g.genTryResult(bodyNode, typ, result)
      g.f.endBlock()
      if g.b.needsTerminator():
        if hasFin:
          # The finalizer runs while the exception is still current.
          g.genFinalizerInFin(fin)
        g.endCatch()
        if g.f.funcletPad == cpi:
          # Branch to a dedicated catchret block so the catchret is in a
          # block that is unambiguously part of the catchpad region (not
          # shared with the nested try's normal path).
          # WebAssemblyLateEHPrepare moves the catchret target to
          # immediately after this block (if not already a layout successor)
          # so the CATCHRET becomes a fall-through, avoiding an out-of-scope
          # BR that the CFG stackify would convert to a throw_ref.
          let crB = g.b.appendBasicBlockInContext(g.lc, g.nn("try.catchret", n))
          discard g.b.buildBr(crB)
          g.b.positionAndMoveToEnd(crB)
          discard g.b.buildCatchRet(cpi, tryEnd)
        else:
          # The handler body already escaped the funclet via a catchret
          # (break / loop exit); the builder is outside the catchpad
          # region, so continue with a plain branch instead of a second
          # catchret from a non-funclet block.
          discard g.b.buildBr(tryEnd)
        # Restore the pad for the next handler / no-match chain, which are
        # generated inside the catchpad region.
        g.f.funcletPad = cpi

    var caughtAll = false
    for i in 1 ..< n.len:
      let ni = n[i]
      if ni.kind != nkExceptBranch:
        break

      if ni.len == 1: # `except:` - catch-all, emitted in the current block
        emitHandler(ni[0])
        caughtAll = true
        break

      for etyp in exceptBranchTypes(ni): # `except T`, `except T as e`
        # Compare the exception's dynamic type against the branch type
        let
          eti = g.genTypeInfo(etyp)
          m = g.callCompilerProc("nlvmCanCatch", [exn, eti])
          # nlvmCanCatch returns a bool (i1); compare against a zero of
          # m's own type, not an i8 constant
          mb =
            g.b.buildICmp(llvm.IntNE, m, m.typeOfX().constNull(), g.nn("try.match", n))
          handler = g.b.appendBasicBlockInContext(g.lc, g.nn("try.handler", n))
          ne = g.b.appendBasicBlockInContext(g.lc, g.nn("try.ne", n))

        discard g.b.buildCondBr(mb, handler, ne)

        g.b.positionAndMoveToEnd(handler)
        emitHandler(ni[^1])

        # No match - keep building the chain
        g.b.positionAndMoveToEnd(ne)

    if not caughtAll:
      # No branch matched - run the finalizer (if any) while the exception is
      # still current, then rethrow to the next outer catch region. This also
      # covers the finally-only case (no except branches at all). Generate in
      # the current block (the last `try.ne`, or the catchpad itself): a
      # dedicated successor block here becomes an EH scope entry and LLVM
      # wraps it in a catch_all that intercepts the rethrow.
      # Make the exception current so the finalizer (if any) and the
      # rethrow below see it.
      g.beginCatch(exn)
      if hasFin:
        g.genFinalizerInFin(fin)

      # The finalizer may escape (return/break/continue), which swallows the
      # in-flight exception and leaves the builder in a predecessor-less block.
      # Only emit the rethrow when the current block is actually reachable;
      # otherwise just terminate the dead block.
      if basicBlockAsValue(g.b.getInsertBlock()).getFirstUse() == nil:
        discard g.b.buildUnreachable()
      else:
        # Re-raise through the runtime rather than llvm.wasm.rethrow: the
        # intrinsic's RETHROW needs a dominating EH pad (getMatchingEHPad
        # crashes on blocks reached only via catchret) and LLVM wraps blocks
        # in a catchpad's funclet in catch_all try_tables that intercept the
        # rethrow with the wrong stack convention, so a nested try's rethrow
        # never reaches the enclosing try. When nested in an enclosing try's
        # *body* (savedPad is nil), emit nlvmReraise as an invoke unwinding
        # to the enclosing try's dispatch - like nlvmRaise calls in a try
        # body - so the enclosing catchpad catches it. Inside an enclosing
        # *handler* (savedPad set) or at the top level a plain call is
        # right: the throw propagates outward to the top-level catch wrapper
        # instead of re-entering the handler already running. nlvmReraise
        # throws via _Unwind_RaiseException, the same runtime mechanism the
        # Itanium (linux) path relies on for bare raises.
        # excPad (this try's catchswitch unwind dest) drives whether this
        # becomes an invoke to the enclosing body try's dispatch or a plain
        # call unwinding to the caller.
        g.reraise()

    g.f.funcletPad = savedPad

  # Continue after the try. Pop our nested-try entry: leaving it on the stack
  # would make a subsequent sibling try compute `withinToken`/`outerUnwind`
  # from this (finished) region and nest its catchswitch inside our catchpad,
  # which fails WinEHPrepare verification. Mirrors the Itanium path's pop.
  discard g.f.nestedTryStmts.pop()
  g.b.positionAndMoveToEnd(tryEnd)
  g.f.funcletPad = savedPad

  if not typ.isEmptyType():
    result =
      g.maybeLoadValue(result.v.getAllocatedType(), result, load and result.v != nil)

proc genNodeTryStmt(g: LLGen, n: PNode, load: bool): LLValue =
  if g.isWasmEH():
    return g.genNodeTryStmtWasm(n, load)

  let typ = n.deepTyp

  if not typ.isEmptyType():
    result =
      LLValue(v: g.localAlloca(typ, g.nn("try.res", n), init = true), storage: OnStack)

  # We create two landing pads: one for when we're in "try" and the other
  # when we're in "except" and want to clean up after the caught
  # exception then continue to an outer try or next frame
  let
    cmps = g.b.appendBasicBlockInContext(g.lc, g.nn("try.cmps", n))
    tryPad = g.genLandingPad(n, false, cmps)
    excPad = g.genLandingPad(n, true, cmps)
    tryEnd = g.b.appendBasicBlockInContext(g.lc, g.nn("try.end", n))

  g.f.nestedTryStmts.add((n, false, false, tryPad, excPad, cmps))

  # Generate code inside try block - anything that raises in here will jump
  # to tryPad
  discard g.f.startBlock(nil, nil)
  g.genTryResult(n[0], typ, result)
  g.f.endBlock()

  # Happy ending - no exception was raised or it was raised and caught
  g.b.buildBrFallthrough(tryEnd)

  # After the current try is done, any nested try must no longer catch
  # exceptions of *this* try - codegen order is important here
  g.f.nestedTryStmts[^1].inExcept = true

  # `cmps` is where we look for handlers that match the exception type - we
  # search the current scope and any parent scopes until we hit a catch-all
  # or resume in the caller frame
  g.b.positionAndMoveToEnd(cmps)

  let
    land = g.buildLoad2(g.f.landingRes.getAllocatedType(), g.f.landingRes)
    landedPtr = g.b.buildExtractValue(land, 0, g.nn("landedptr", n))
    landedTypeId = g.b.buildExtractValue(land, 1, g.nn("landedti", n))

  var hasCatchAll = false

  for i in 1 ..< n.len:
    let ni = n[i]
    if ni.kind != nkExceptBranch:
      break

    if ni.len == 1: # `except:`
      # TODO detect type id here too for foreign exceptions?
      # catch-all
      hasCatchAll = true

      g.beginCatch(landedPtr)

      discard g.f.startBlock(nil, nil)
      g.genTryResult(ni[0], typ, result)
      g.f.endBlock()

      if g.b.needsTerminator():
        # Looks like exception was handled, release and jump to end-of-block
        g.endCatch()
        discard g.b.buildBr(tryEnd)
    else:
      for etyp in exceptBranchTypes(ni): # `except A`, `except A as a`
        # exception handler body will duplicated for every type
        # TODO we could avoid this..

        let eti = g.genTypeInfo(etyp)

        # Compare raised type with exception handler type
        let
          eq = g.b.appendBasicBlockInContext(g.lc, g.nn("try.eq", n))
          ne = g.b.appendBasicBlockInContext(g.lc, g.nn("try.ne", n))
          localTypeId = g.callEhTypeIdFor(eti)
          isEq =
            g.b.buildICmp(llvm.IntEQ, landedTypeId, localTypeId, g.nn("try.iseq", n))

        discard g.b.buildCondBr(isEq, eq, ne)

        g.b.positionBuilderAtEnd(eq)

        # Exception type matched, emit handler
        g.beginCatch(landedPtr)

        discard g.f.startBlock(nil, nil)
        g.genTryResult(ni[^1], typ, result)
        g.f.endBlock()

        if g.b.needsTerminator():
          # Looks like exception was handled, release and jump to end-of-block
          g.endCatch()

          discard g.b.buildBr(tryEnd)

        # No match, keep building
        g.b.positionBuilderAtEnd(ne)

  g.b.moveToEnd(excPad)

  let fin = n.finNode
  if fin != nil:
    # The finalizer is added right before the end of ever possible exit from
    # the try scope - outside of try, but inside of except (ie when the finally
    # code runs inside an `except`, `getCurrentException` still points to the
    # exception corresponding to that `except`)
    g.f.nestedTryStmts[^1].inFin = true
    if not hasCatchAll:
      # If there's no catch-all, the exceptions that are not caught need to
      # have the finally code run as well - in the section above we tried
      # matching all types that were meant to be caught so here we build the
      # finally code in the section where none of the types matched - then
      # reraise.
      g.beginCatch(landedPtr)

      g.genFinalizer(fin)

      g.reraise()

      # With the finalizer done, we've done everything that happens "inside"
      # the context of the raised exception
      discard g.f.nestedTryStmts.pop()
      g.b.positionAndMoveToEnd(tryEnd)
    else:
      discard g.f.nestedTryStmts.pop()
      g.b.buildBrFallthrough(tryEnd)
      g.b.positionAndMoveToEnd(tryEnd)

    # Emit finalizer code in happy path (entry already popped above, so
    # no inFin guard - see genFinalizerInFin for the guarded variant)
    g.genFinalizer(fin)
  else:
    # There is no finalizer - the current exception handling context is finished
    # and we move on to search the next one
    discard g.f.nestedTryStmts.pop()

    if not hasCatchAll:
      # Move on to the parent type comparison section
      discard g.b.buildBr(g.nearestBodyTryCmps())
    else:
      g.b.buildBrFallthrough(tryEnd)

    g.b.positionAndMoveToEnd(tryEnd)

  if not typ.isEmptyType():
    result = g.maybeLoadValue(typ, result, load and result.v != nil)

# Tells whether `node` is reachable from `ancestor` - used to detect a `raise`
# that is already inside a finally block we are about to generate (#26189).
proc isDescendant(ancestor, node: PNode): bool =
  var stack = @[ancestor]
  var seen = initTable[int, bool]()
  while stack.len > 0:
    let m = stack.pop()
    if m == node:
      return true
    if seen.hasKey(cast[int](m)):
      continue
    seen[cast[int](m)] = true
    for c in m:
      stack.add(c)

proc genInnermostExceptFinalizer(g: LLGen) =
  ## Run the `finally` of the innermost try when leaving its `except`
  ## block via `raise` (only when that entry is on top and not already
  ## running its finalizer).
  if g.f.nestedTryStmts.len > 0 and g.f.nestedTryStmts[^1].inExcept and
      not g.f.nestedTryStmts[^1].inFin:
    let fin = g.f.nestedTryStmts[^1].n.finNode
    if fin != nil:
      g.genFinalizer(fin)

proc genNodeRaiseStmt(g: LLGen, n: PNode) =
  # A `raise` that needs a temporary (e.g. `raise f(getCurrentException())`)
  # is wrapped in a try/finally by the frontend - such a try has no except
  # branches and cannot handle the raise, so look past it to decide whether
  # the raise leaves an `except` block (#25037). A `raise` that is itself
  # inside the finally of the try we're leaving must not pop or re-run that
  # finally - it is already running, and regenerating it would recurse forever
  # (#26189). `inFin` is not reliable here, so check the node directly.
  var popExcept = false
  for i in countdown(g.f.nestedTryStmts.high, 0):
    let e = g.f.nestedTryStmts[i]
    if e.inExcept or e.n[1].kind == nkExceptBranch:
      let fin = e.n.finNode
      popExcept =
        e.inExcept and not e.inFin and (fin == nil or not isDescendant(fin, n))
      break

  if n[0].kind != nkEmpty:
    # Evaluate the raise expression before anything else - like the C backend -
    # so that `getCurrentException()` inside the expression still sees the
    # exception being handled
    let ax = g.genNode(n[0], true).v

    # Run the finally of the `except` block we're leaving (original behaviour:
    # only when the innermost entry is the except block itself)
    g.genInnermostExceptFinalizer()

    if popExcept:
      # A new `raise` that leaves the `except` block we're in must pop the
      # exception being handled from the current exception chain - like at
      # the end of the handler
      g.endCatch()

    discard g.callCompilerProc("nlvmRaise", [ax], noReturn = true)
  else:
    # A bare `raise` (reraise) must not pop the exception being handled, as
    # the reraise mechanism reuses the exception from the chain and the
    # outer handler will pop it
    g.genInnermostExceptFinalizer()

    # On wasm, emit the reraise as an invoke unwinding to the nearest
    # enclosing try in its body (skipping the current handler entry) - a
    # plain call inside this handler's funclet gets wrapped by LLVM in a
    # catch_all that intercepts the throw with the wrong stack convention.
    # The Itanium path already emits this as an invoke (to excPad) and
    # relies on the personality mechanism, so it keeps the plain call.
    let dispatch =
      if g.isWasmEH():
        g.nearestBodyTryPad(g.f.nestedTryStmts.high - 1)
      else:
        nil
    if dispatch != nil:
      let sym = g.graph.getCompilerProc("nlvmReraise")
      let f = g.genFunctionWithBody(sym).v
      discard g.buildInvoke2(
        f.globalGetValueType(), f, [], g.getUnreachableBlock(), dispatch, ""
      )
    else:
      g.reraise()

proc blockLeave(g: LLGen, howManyTrys: int) =
  var stack = newSeq[LLEhEntry](0)
  var excepts = 0

  for i in 1 .. howManyTrys:
    # The finally block conceptually runs after the try block has ended, so
    # we pop entries here as we go through the list
    let tryStmt = g.f.nestedTryStmts.pop

    stack.add(tryStmt)

    # Leaving an `except` handler via return/break must release the handled
    # exception, otherwise ehGlobals.caughtExceptions keeps pointing at it and
    # getCurrentException/Msg return a stale value. Mirror the C backend's
    # `blockLeaveActions`, which pops one exception per `except` level left.
    if tryStmt.inExcept and not tryStmt.inFin:
      inc excepts

    let fin = tryStmt.n.finNode
    # Run the finalizer when leaving the try scope through return/break/continue,
    # whether from the body or from a handler. `inFin` guards against re-running
    # a finalizer that is already running.
    if fin != nil and not tryStmt.inFin:
      g.genFinalizer(fin)

  for i in countdown(howManyTrys - 1, 0):
    g.f.nestedTryStmts.add(stack[i])

  for i in 1 .. excepts:
    g.endCatch()

# Branch to `target`. When emitting inside a WebAssembly funclet (an except
# handler's catchpad or a finally's cleanuppad), a plain branch out of the
# funclet is invalid IR - the funclet region may only be left through its
# return instruction (catchret). Emit a catchret to a trampoline block that
# lives outside the funclet and branches on to the real target. This mirrors
# how clang lowers `return`/`break` from inside a catch block (its `catchret`
# to a `catchret.dest` block that performs the actual control flow).
proc genBrOrCatchRet(g: LLGen, target: llvm.BasicBlockRef, n: PNode) =
  if g.f.funcletPad != nil:
    let trampoline = g.b.appendBasicBlockInContext(g.lc, g.nn("exit.tramp", n))
    discard g.b.buildCatchRet(g.f.funcletPad, trampoline)
    g.b.positionAndMoveToEnd(trampoline)
    discard g.b.buildBr(target)
  else:
    discard g.b.buildBr(target)

proc genNodeReturnStmt(g: LLGen, n: PNode) =
  if (n[0].kind != nkEmpty):
    g.genNode(n[0])

  g.blockLeave(g.f.nestedTryStmts.len)

  g.genBrOrCatchRet(g.section(g.f, secReturn), n)

  g.b.positionBuilderAtEnd(g.getDeadBlock())

proc genNodeBreakStmt(g: LLGen, n: PNode) =
  p("b", n[0], g.depth)

  var idx = g.f.breakIdx

  if n[0].kind != nkEmpty:
    # named break?
    let sym = n[0].sym
    assert(sym.loc.k == locOther)
    idx = sym.position - 1
  else:
    # an unnamed 'break' can only break a loop after 'transf' pass:
    while idx >= 0 and not g.f.blocks[idx].isLoop:
      dec idx
    if idx < 0 or not g.f.blocks[idx].isLoop:
      internalError(g.config, n.info, "no loop to break")

  let s = g.f.blocks[idx]

  g.blockLeave(g.f.nestedTryStmts.len - s.nestedTryStmts)

  # similar to return, there might be more stuff after a break that messes
  # things up - we add an extra block just in case
  # TODO: one case when this happens is with finally blocks, which are
  # currently broken anyway, but this way at least the generated bytecode is
  # valid
  let cont = g.b.appendBasicBlockInContext(g.lc, g.nn("block.cont", n))
  if s.exit == nil:
    s.exit = g.b.appendBasicBlockInContext(g.lc, g.nn("block.exit", n))
  g.genBrOrCatchRet(s.exit, n)
  g.b.positionBuilderAtEnd(cont)

proc genNodeBlockStmt(g: LLGen, n: PNode) =
  preserve(g.f.breakIdx):
    g.f.breakIdx = g.f.startBlock(n[0], nil)
    if n[0].kind != nkEmpty:
      # named block?
      var sym = n[0].sym
      sym.locImpl.k = locOther
      sym.position = g.f.breakIdx + 1
    g.genNode(n[1])
    let scope = g.f.endBlock()

    if scope.exit != nil:
      if g.f.funcletPad != nil:
        # scope.exit is also a catchret destination (some break targets it),
        # so it lives outside the funclet. Leaving the funclet from here
        # needs a catchret, and once the builder is at scope.exit it is
        # outside the funclet region - subsequent code must not carry the
        # funclet operand bundle or catchret from this pad.
        g.genBrOrCatchRet(scope.exit, n)
        g.f.funcletPad = nil
      else:
        g.b.buildBrFallthrough(scope.exit)
      g.b.positionAndMoveToEnd(scope.exit)

proc genNodeDiscardStmt(g: LLGen, n: PNode) =
  if n[0].kind != nkEmpty:
    discard g.genNode(n[0], false)

proc genNodeStmtListExpr(g: LLGen, n: PNode, load: bool, dest: LLValue): LLValue =
  for s in n.sons[0 ..^ 2]:
    g.genNode(s)
  if n.sons.len > 0:
    g.genNode(n[^1], load, dest)
  else:
    LLValue()

proc genNodeBlockExpr(g: LLGen, n: PNode, load: bool, dest: LLValue): LLValue =
  preserve(g.f.breakIdx):
    g.f.breakIdx = g.f.startBlock(n[0], nil)
    if n[0].kind != nkEmpty:
      # named block?
      var sym = n[0].sym
      sym.locImpl.k = locOther
      sym.position = g.f.breakIdx + 1

    result = g.genNode(n[1], load, dest)
    let scope = g.f.endBlock()

    if scope.exit != nil:
      g.b.buildBrFallthrough(scope.exit)
      g.b.positionAndMoveToEnd(scope.exit)

proc genNodeClosure(g: LLGen, n: PNode, load: bool): LLValue =
  let
    ax = g.genNode(n[0], true).v
    bx = g.genNode(n[1], true).v
    ty = g.llType(n.typ)
    v = g.localAlloca(n.typ, g.nn("clox.res", n))

  discard g.buildStore(ax, g.b.buildStructGEP2(ty, v, 0, g.nn("ClP_0", n)))
  discard g.buildStore(bx, g.b.buildStructGEP2(ty, v, 1, g.nn("ClE_0", n)))

  LLValue(v: g.maybeLoadValue(ty, v, load), storage: OnStack)

proc genNodeGotoState(g: LLGen, n: PNode) =
  let ax = g.genNode(n[0], true).v

  let l = g.config.lastOrd(n[0].typ).toInt # TODO Int128

  let prereturn = g.b.appendBasicBlockInContext(g.lc, g.nn("goto.prereturn", n))

  g.f.blocks[g.f.blocks.len - 1].goto = g.b.buildSwitch(ax, prereturn, (l + 1).cuint)

  g.b.positionBuilderAtEnd(prereturn)

  g.blockLeave(g.f.nestedTryStmts.len)
  discard g.b.buildBr(g.section(g.f, secReturn))

  # Sometimes, there's litter after the gotostate switch - add a block for it!
  g.b.positionBuilderAtEnd(g.getDeadBlock())

proc genNodeState(g: LLGen, n: PNode) =
  let state = g.b.appendBasicBlockInContext(g.lc, g.nn("state." & $n[0].intVal, n))
  g.b.buildBrFallthrough(state)
  g.b.positionBuilderAtEnd(state)
  for i in 0 .. g.f.blocks.len - 1:
    if g.f.blocks[g.f.blocks.len - i - 1].goto != nil:
      g.f.blocks[g.f.blocks.len - i - 1].goto.addCase(
        g.constNimInt(n[0].intVal.int), state
      )
      break

proc genNodeBreakState(g: LLGen, n: PNode): LLValue =
  # TODO C code casts to int* and reads second value.. uh, I guess we should be
  # able to do better
  let a =
    if n[0].kind == nkClosure:
      let
        ax = g.genNode(n[0][1], true).v
        ty = g.llType(n[0][1].typ[0]) # typ = ref Env
      g.b.buildStructGEP2(ty, ax, 1, g.nn("state.break.cnt", n))
    else:
      let
        ax = g.genNode(n[0], false).v
        ag = g.buildClosureEnvGEP(ax)
        al = g.buildLoad2(g.ptrTy, ag)
      g.b.buildInboundsGEP2(g.intTy, al, [g.gep1], g.nn("state.break.cnt", n))

  let s = g.buildLoad2(g.intTy, a)
  LLValue(v: g.b.buildICmp(llvm.IntSLT, s, g.ni0, g.nn("state.break.cmp", n)))

proc genNodeTupleConstr(g: LLGen, n: PNode, load: bool, dest: LLValue): LLValue =
  genNodePar(g, n, load, dest)

proc genSons(g: LLGen, n: PNode) =
  for s in n:
    g.genNode(s)

proc genNode(
    g: LLGen, n: PNode, load: bool, dest: LLValue, prepareMutation: bool
): LLValue =
  p(if load: "l" else: "p", n, g.depth)

  g.depth += 1

  g.debugUpdateLoc(n)

  case n.kind
  of nkEmpty:
    discard
  of nkSym:
    result = g.genNodeSym(n, load)
  of nkCharLit .. nkUInt64Lit:
    result = g.genNodeIntLit(n, load)
  of nkFloatLit .. nkFloat128Lit:
    result = g.genNodeFloatLit(n, load)
  of nkStrLit .. nkTripleStrLit:
    result = g.genNodeStrLit(n, load)
  of nkNilLit:
    result = g.genNodeNilLit(n, load)
  of nkCallKinds:
    result = g.genNodeCall(n, load, dest)
  of nkExprColonExpr:
    result = g.genNode(n[1], load, dest)
  of nkIdentDefs:
    g.genNodeIdentDefs(n)
  of nkVarTuple:
    g.genNodeVarTuple(n)
  of nkPar:
    result = g.genNodePar(n, load, dest)
  of nkObjConstr:
    result = g.genNodeObjConstr(n, load, dest)
  of nkCurly:
    result = g.genNodeCurly(n, load)
  of nkBracket:
    result = g.genNodeBracket(n, load)
  of nkBracketExpr:
    result = g.genNodeBracketExpr(n, load, prepareMutation)
  of nkDotExpr:
    result = g.genNodeDotExpr(n, load)
  of nkCheckedFieldExpr:
    result = g.genNodeCheckedField(n, load)
  of nkDerefExpr, nkHiddenDeref:
    result = g.genNodeDeref(n, load)
  of nkIfExpr:
    result = g.genNodeIfExpr(n, load)
  of nkLambda, nkDo:
    result = g.genNodeLambda(n)
  of nkHiddenStdConv, nkHiddenSubConv, nkConv:
    result = g.genNodeConv(n, load)
  of nkCast:
    result = g.genNodeCast(n, load)
  of nkAddr, nkHiddenAddr:
    result = g.genNodeAddr(n)
  of nkObjDownConv:
    result = g.genNodeObjDownConv(n, load)
  of nkObjUpConv:
    result = g.genNodeObjUpConv(n, load)
  of nkChckRangeF, nkChckRange64, nkChckRange:
    result = g.genNodeChckRange(n, load)
  of nkStringToCString:
    result = g.genNodeStringToCString(n)
  of nkCStringToString:
    result = g.genMagicToStr(n, "cstrToNimstr")
  of nkAsgn:
    g.genNodeAsgn(n)
  of nkFastAsgn, nkSinkAsgn:
    g.genNodeFastAsgn(n)
  of nkProcDef, nkFuncDef, nkMethodDef, nkConverterDef:
    g.genNodeProcDef(n)
  of nkPragma:
    for s in n:
      let p = whichPragma(s)
      case p
      of wAsm, wEmit:
        g.config.internalError(n.info, $p & " pragma not supported")
      else:
        discard
  of nkPragmaBlock:
    # Check for cast(uncheckedAssign) pragma
    let inUncheckedAssignSection = ord(
      n[0].anyIt(whichPragma(it) == wCast and whichPragma(it[1]) == wUncheckedAssign)
    )

    inc g.f.inUncheckedAssignSection, inUncheckedAssignSection
    result = g.genNode(n.lastSon, load)
    dec g.f.inUncheckedAssignSection, inUncheckedAssignSection
  of nkIfStmt:
    result = g.genNodeIfStmt(n)
  # if in case! see tcaststm.nim
  of nkWhenStmt:
    result = g.genNodeWhenStmt(n, load)
  of nkWhileStmt:
    g.genNodeWhileStmt(n)
  of nkCaseStmt:
    result = g.genNodeCaseStmt(n, load)
  # Sometimes seen as expression!
  of nkVarSection, nkLetSection, nkConstSection:
    g.genSons(n)
  of nkConstDef:
    g.genNodeConstDef(n)
  of nkTryStmt, nkHiddenTryStmt:
    result = g.genNodeTryStmt(n, load)
  of nkRaiseStmt:
    g.genNodeRaiseStmt(n)
  of nkReturnStmt:
    g.genNodeReturnStmt(n)
  of nkBreakStmt:
    g.genNodeBreakStmt(n)
  of nkBlockStmt:
    g.genNodeBlockStmt(n)
  of nkDiscardStmt:
    g.genNodeDiscardStmt(n)
  of nkStmtList:
    g.genSons(n)
  of nkStmtListExpr:
    result = g.genNodeStmtListExpr(n, load, dest)
  of nkBlockExpr:
    result = g.genNodeBlockExpr(n, load, dest)
  of nkClosure:
    result = g.genNodeClosure(n, load)
  of nkGotoState:
    g.genNodeGotoState(n)
  of nkState:
    g.genNodeState(n)
  of nkBreakState:
    result = g.genNodeBreakState(n)
  of nkTupleConstr:
    result = g.genNodeTupleConstr(n, load, dest)
  of nkMixinStmt, nkBindStmt:
    discard
  of nkTypeSection, nkCommentStmt, nkIteratorDef, nkIncludeStmt, nkImportStmt,
      nkImportExceptStmt, nkExportStmt, nkExportExceptStmt, nkFromStmt, nkTemplateDef,
      nkMacroDef, nkArgList:
    discard
  else:
    g.config.internalError(n.info, "Unhandled node: " & $n)

  g.depth -= 1

proc newLLGen(
    graph: ModuleGraph,
    idgen: IdGenerator,
    target: string,
    tm: TargetMachineRef,
    lto: LtoKind,
): LLGen =
  if graph.config.usesSso() and
      graph.config.selectedGC in {gcArc, gcOrc, gcYrc, gcAtomicArc, gcHooks}:
    graph.config.internalError(
      "nlvm does not support SSO strings (--strings:sso) with this memory manager"
    )

  let
    lc = llvm.contextCreate()

    name = graph.config.m.fileInfos[graph.config.projectMainIdx.int].shortName
    intType = llvm.intTypeInContext(lc, graph.config.target.intSize.cuint * 8)
    charType = llvm.int8TypeInContext(lc)

  var orc: OrcLLJITRef

  if optWasNimscript in graph.config.globalOptions:
    block MakeJIT:
      let err = orcCreateLLJIT(addr orc, nil)
      if not err.isNil:
        graph.config.internalError($err.getErrorMessage)

    let mainJD = orcLLJITGetMainJITDylib(orc)

    block MakeResolver:
      # Resolve symbols in the currently running process - this is a lazy way of
      # making the JIT find the C library and anything else in the nlvm binary.
      var processSymbolsGenerator: OrcDefinitionGeneratorRef
      let err = orcCreateDynamicLibrarySearchGeneratorForProcess(
        addr processSymbolsGenerator, orcLLJITGetGlobalPrefix(orc), nil, nil
      )
      if not err.isNil:
        graph.config.internalError($err.getErrorMessage)

      orcJITDylibAddGenerator(mainJD, processSymbolsGenerator)

  result = LLGen(
    graph: graph,
    lc: lc,
    m: llvm.moduleCreateWithNameInContext(name, lc),
    tm: tm,
    b: llvm.createBuilderInContext(lc),
    idgen: idgen,
    cintTy: llvm.int32TypeInContext(lc), # TODO load from stdlib
    csizetTy: intType, # TODO load from stdlib
    strLitFlag: int64(1'i64 shl (graph.config.target.intSize * 8 - 2)),
    attrNoInline: lc.createEnumAttribute(llvm.attrNoInline, 0),
    attrNoReturn: lc.createEnumAttribute(llvm.attrNoReturn, 0),
    attrNoUnwind: lc.createEnumAttribute(llvm.attrNoUnwind, 0),
    attrFPAll: lc.createStringAttribute("frame-pointer", "all"),
    attrCold: lc.createEnumAttribute(llvm.attrCold, 0),
    attrNonnull: lc.createEnumAttribute(llvm.attrNonnull, 0),
    attrNoalias: lc.createEnumAttribute(llvm.attrNoalias, 0),
    attrOptsize: lc.createEnumAttribute(llvm.attrOptsize, 0),
    symbols: initTable[int, LLValue](),
    gmarkers: initTable[int, llvm.ValueRef](),
    markers: initTable[SigHash, llvm.ValueRef](),
    nodeInfos: initTable[SigHash, llvm.ValueRef](),
    typeInfos: initTable[SigHash, llvm.ValueRef](),
    types: initTable[SigHash, llvm.TypeRef](),
    sigConflicts: initCountTable[SigHash](),
    tgtExportLinkage:
      if graph.config.isWasmEH(): llvm.ExternalLinkage else: llvm.CommonLinkage,
    lto: lto,
    orc: orc,
  )

  var g = result

  g.m.setModuleDataLayout(tm.createTargetDataLayout())
  g.m.setTarget(target)

  block:
    proc s(t: TTypeKind, v: llvm.TypeRef) =
      g.primitives[t] = v

    # Storage type for bool (i8): values are i1, see llType/llStorageType
    s(tyBool, llvm.int8TypeInContext(lc))
    s(tyChar, charType)
    s(tyNil, g.ptrTy)
    s(tyNone, g.ptrTy) # found in `func f(s: openArray, ...)`
    # tyTyped appears for example in `echo()` as the element type of the array
    s(tyTyped, g.ptrTy)
    s(tyPointer, g.ptrTy)
    s(tyCString, g.ptrTy)
    s(tyInt, intType)
    s(tyInt8, llvm.int8TypeInContext(lc))
    s(tyInt16, llvm.int16TypeInContext(lc))
    s(tyInt32, llvm.int32TypeInContext(lc))
    s(tyInt64, llvm.int64TypeInContext(lc))
    s(tyFloat, llvm.doubleTypeInContext(lc))
    s(tyFloat32, llvm.floatTypeInContext(lc))
    s(tyFloat64, llvm.doubleTypeInContext(lc))
    s(tyFloat128, llvm.fP128TypeInContext(lc))
    s(tyUInt, g.primitives[tyInt])
    s(tyUInt8, llvm.int8TypeInContext(lc))
    s(tyUInt16, llvm.int16TypeInContext(lc))
    s(tyUInt32, llvm.int32TypeInContext(lc))
    s(tyUInt64, llvm.int64TypeInContext(lc))

  g.gep0 = g.constGEPIdx(0)
  g.gep1 = g.constGEPIdx(1)
  g.ni0 = g.constNimInt(0)
  # Byte (storage-form) bool constants, for byte-addressed atomics
  # only; bool values are i1 (use constInt1).
  g.nb = [
    g.primitives[tyBool].constInt(0, llvm.False),
    g.primitives[tyBool].constInt(1, llvm.False),
  ]
  g.nullPtr = g.ptrTy.constNull()

  if optCDebug in graph.config.globalOptions:
    let d = llvm.createDIBuilder(g.m)
    g.d = d
    g.dfiles = initTable[int, llvm.MetadataRef]()
    g.dstructs = initTable[SigHash, llvm.MetadataRef]()
    g.dbgKind = llvm.getMDKindIDInContext(g.lc, "dbg")
    let df = g.debugGetFile(graph.config.projectMainIdx)
    let isOptimized = False # TODO fetch from flags?
    let flags = "" # TODO Compiler flags
    let runtimeVer = 0.cuint # TODO not used for nim?
    g.dcu = d.dIBuilderCreateCompileUnit(
      DWARFSourceLanguageC99, df, "nlvm", 4, isOptimized, flags, flags.len.csize_t,
      runtimeVer, "", 0, DWARFEmissionFull, 0, False, False, nil, 0, nil, 0,
    )

    proc add(ty: TTypeKind, n: string, sz: uint64, enc: cuint) =
      g.dtypes[ty] = d.dIBuilderCreateBasicType(n, sz, enc)

    add(tyBool, "bool", 8, DW_ATE_boolean)
    add(tyChar, "char", 8, DW_ATE_unsigned_char)
    g.dtypes[tyPointer] =
      d.dIBuilderCreatePointerType(g.dtypes[tyChar], g.ptrBits, g.ptrBits, "pointer")

    add(tyInt, "int", 64, DW_ATE_signed)
    add(tyInt8, "int8", 8, DW_ATE_signed)
    add(tyInt16, "int16", 16, DW_ATE_signed)
    add(tyInt32, "int32", 32, DW_ATE_signed)
    add(tyInt64, "int64", 64, DW_ATE_signed)
    add(tyFloat, "float", 64, DW_ATE_float)
    add(tyFloat32, "float32", 32, DW_ATE_float)
    add(tyFloat64, "float64", 64, DW_ATE_float)
    add(tyFloat128, "float128", 128, DW_ATE_float)
    add(tyUInt, "uint", 64, DW_ATE_unsigned)
    add(tyUInt8, "uint8", 8, DW_ATE_unsigned)
    add(tyUInt16, "uint16", 16, DW_ATE_unsigned)
    add(tyUInt32, "uint32", 32, DW_ATE_unsigned)
    add(tyUInt64, "uint64", 64, DW_ATE_unsigned)

    g.dtypes[tyCString] =
      g.d.dIBuilderCreatePointerType(g.dtypes[tyChar], g.ptrBits, g.ptrBits, "")

    # Magic string, see https://groups.google.com/forum/#!topic/llvm-dev/1O955wQjmaQ
    g.m.addModuleFlag(
      ModuleFlagBehaviorWarning, "Dwarf Version", valueAsMetadata(g.constInt32(4))
    )
    g.m.addModuleFlag(
      ModuleFlagBehaviorWarning,
      "Debug Info Version",
      valueAsMetadata(g.constInt32(llvm.debugMetadataVersion().int32)),
    )

proc genLoadLibrary(
    g: LLGen, libPath: string, syms: seq[tuple[name: string, global: llvm.ValueRef]]
) =
  var candidates: seq[string]
  libPath.libCandidates(candidates)

  var
    values: seq[llvm.ValueRef]
    blocks: seq[llvm.BasicBlockRef]

  let
    ldone = g.b.appendBasicBlockInContext(g.lc, g.nn("dynlib.loaded"))
    lmissing = g.b.appendBasicBlockInContext(g.lc, g.nn("dynlib.missing"))

  for i, c in candidates.pairs():
    let h = g.callCompilerProc("nimLoadLibrary", [g.genStrLit(c)])
    values.add h
    blocks.add g.b.getInsertBlock()

    let cmp = g.b.buildICmp(llvm.IntNE, h, g.nullPtr, "dynlib.isnil")

    if i == candidates.high():
      discard g.b.buildCondBr(cmp, ldone, lmissing)
    else:
      let next = g.b.appendBasicBlockInContext(g.lc, g.nn("dynlib.next"))
      discard g.b.buildCondBr(cmp, ldone, next)
      g.b.positionBuilderAtEnd(next)

  g.b.positionAndMoveToEnd(lmissing)
  discard g.callCompilerProc("nimLoadLibraryError", [g.genStrLit(libPath)])
  discard g.b.buildUnreachable()

  g.b.positionAndMoveToEnd(ldone)
  let h =
    if values.len > 1:
      let phi = g.b.buildPHI(g.ptrTy, g.nn("dynlib.h"))
      phi.addIncoming(values, blocks)
      phi
    else:
      values[0]

  for dlsym in syms:
    let symAddr =
      g.callCompilerProc("nimGetProcAddr", [h, g.constCStringPtr(dlsym.name)])
    discard g.buildStore(symAddr, dlsym.global)

proc genEntryCall(g: LLGen, f: llvm.ValueRef, unwind: llvm.BasicBlockRef) =
  ## Call a module init / user `main` function from the entry point. With a
  ## non-nil `unwind` (wasm top-level catch dispatch) the call is an
  ## `invoke` so a propagating exception lands in the catchpad; otherwise
  ## a plain call.
  if unwind != nil:
    let thenB = g.b.appendBasicBlockInContext(g.lc, g.nn("top.then"))
    discard g.b.buildInvoke2(f.globalGetValueType(), f, [], thenB, unwind, "")
    g.b.positionAndMoveToEnd(thenB)
  else:
    discard g.buildCall2(f.globalGetValueType(), f, [], "")

proc genEntryCalls(g: LLGen, isCMain: bool, unwind: llvm.BasicBlockRef) =
  ## Run all pending module inits, then the user's `main` (the C backend's
  ## main template does the same, after the module init code).
  for init in g.inits:
    g.genEntryCall(init, unwind)
  g.inits.reset()
  if isCMain and g.mainProc != nil:
    g.genEntryCall(g.genFunctionWithBody(g.mainProc).v, unwind)

proc genMain(g: LLGen) =
  let
    # `main` is the regular C library entry point
    isEntryPoint =
      {optNoMain, optGenDynLib, optGenStaticLib} * g.config.globalOptions == {}
    isCMain = isEntryPoint and g.config.target.targetOS != osStandAlone
    llMainType =
      if isCMain:
        llvm.functionType(g.cintTy, [g.cintTy, g.ptrTy])
      else:
        llvm.functionType(g.voidTy, [])
        # g.primitives[tyCString].pointerType()
    mainName =
      if isCMain:
        if g.config.target.targetOS == osWasiP1: "__main_argc_argv" else: "main"
      elif g.config.target.targetOS == osWasiP1 and
        optGenDynLib in g.config.globalOptions:
        # TODO look for -mexec-model in linker options
        "_initialize"
      elif isEntryPoint:
        "_start"
      else:
        ".nlvm.main"
    main = g.addNimFunction(mainName, llMainType)
    f = g.newLLFunc(main, nil)

  if not isEntryPoint:
    main.setLinkage(llvm.InternalLinkage)
    # TODO https://github.com/nim-lang/Nim/issues/26221
    if optGenStaticLib notin g.config.globalOptions:
      g.ctors.add main
  else:
    main.setVisibility(llvm.HiddenVisibility)

  discard f.startBlock(nil, g.section(f, secReturn))

  g.withFunc(f):
    g.withBlock(g.section(f, secArgs)):
      if g.d != nil:
        if isCMain:
          let types = [
            g.dtypes[tyInt32],
            g.dtypes[tyInt32],
            g.d.dIBuilderCreatePointerType(
              g.d.dIBuilderCreatePointerType(g.dtypes[tyChar], g.ptrBits, g.ptrBits, ""),
              g.ptrBits,
              g.ptrBits,
              "",
            ),
          ]
          f.ds = g.debugFunction(nil, types, main)
          let dl = g.lc.dIBuilderCreateDebugLocation(1, 1, f.ds, nil)
          g.b.setCurrentDebugLocation2(dl)

          let f0 = main.getFirstParam()
          let f1 = f0.getNextParam()
          let argc = g.localAlloca(f0.typeOfX(), g.nn("argc"))
          let argv = g.localAlloca(f1.typeOfX(), g.nn("argv"))
          discard g.buildStore(f0, argc)
          discard g.buildStore(f1, argv)

          let vd0 = g.d.dIBuilderCreateParameterVariable(
            f.ds,
            "argc",
            1,
            g.debugGetFile(g.config.projectMainIdx),
            0,
            g.dtypes[tyInt],
            false,
            0,
          )
          discard g.d.dIBuilderInsertDeclareRecordAtEnd(
            argc, vd0, g.d.dIBuilderCreateExpression(nil, 0), dl, g.b.getInsertBlock()
          )

          let vd1 = g.d.dIBuilderCreateParameterVariable(
            g.f.ds,
            "argv",
            2,
            g.debugGetFile(g.config.projectMainIdx),
            0,
            g.d.dIBuilderCreatePointerType(
              g.dtypes[tyCString], g.ptrBits, g.ptrBits, ""
            ),
            false,
            0,
          )
          discard g.d.dIBuilderInsertDeclareRecordAtEnd(
            argv, vd1, g.d.dIBuilderCreateExpression(nil, 0), dl, g.b.getInsertBlock()
          )
        else:
          let types = [g.dtypes[tyVoid]]
          f.ds = g.debugFunction(nil, types, main)
          let dl = g.lc.dIBuilderCreateDebugLocation(1, 1, f.ds, nil)
          g.b.setCurrentDebugLocation2(dl)

      if g.config.target.targetOS != osStandAlone and
          g.config.selectedGC notin {gcNone, gcArc, gcAtomicArc, gcOrc}:
        let sym = g.graph.getCompilerProc("initStackBottomWith")
        if sym == nil:
          g.config.internalError("compiler proc not found: initStackBottomWith")
        # generate function to capture its deps
        discard g.genFunctionWithBody(sym).v

      # Load dynamic libraries and bind their symbols - this must be done in
      # a specific order:
      # * load RTL symbols
      # * set stack bottom (which needs RTL symbols)
      # * load other symbols
      # * run init code (which may require any/all symbols)
      for libPath, syms in g.dynlibLibs.mpairs:
        if libPath in ["nimrtl.dll", "libnimrtl.dylib", "libnimrtl.so"]:
          g.genLoadLibrary(libPath, syms)

      if g.config.target.targetOS != osStandAlone and
          g.config.selectedGC notin {gcNone, gcArc, gcAtomicArc, gcOrc}:
        let bottom = g.localAlloca(g.primitives[tyInt], g.nn("bottom"))
        # bottom.setVolatile(llvm.True)
        discard g.callCompilerProc("initStackBottomWith", [bottom])

      for libPath, syms in g.dynlibLibs.mpairs:
        if libPath notin ["nimrtl.dll", "libnimrtl.dylib", "libnimrtl.so"]:
          g.genLoadLibrary(libPath, syms)

      if isCMain:
        let cmdCount = g.m.getNamedGlobal("cmdCount")
        if cmdCount != nil:
          cmdCount.setLinkage(llvm.PrivateLinkage)
          cmdCount.setInitializer(cmdCount.globalGetValueType().constNull())
          discard g.buildStore(main.getParam(0), cmdCount)

        let cmdLine = g.m.getNamedGlobal("cmdLine")
        if cmdLine != nil:
          cmdLine.setLinkage(llvm.PrivateLinkage)
          cmdLine.setInitializer(cmdLine.globalGetValueType().constNull())
          discard g.buildStore(
            g.b.buildBitCast(main.getParam(1), cmdLine.globalGetValueType(), ""),
            cmdLine,
          )

      if g.isWasmEH() and (g.inits.len > 0 or (isCMain and g.mainProc != nil)):
        # Top-level wrapper: run the init and main code inside a catch-all
        # region so an exception that propagates to the top of the stack is
        # reported via unhandledException ("Error: unhandled exception: ...")
        # instead of trapping at the module boundary.
        g.setWasmEhFuncAttrs(main)

        let
          cur = g.b.getInsertBlock()
          topDispatch = g.b.appendBasicBlockInContext(g.lc, g.nn("top.dispatch"))
          topCatch = g.b.appendBasicBlockInContext(g.lc, g.nn("top.catch"))

        g.b.positionAndMoveToEnd(topDispatch)
        let topSw = g.emitCatchSwitch(nil, nil, topCatch, g.nn("top.sw"))

        g.b.positionAndMoveToEnd(topCatch)
        let topCpi = g.emitCatchPad(topSw, g.nn("top.cpi"))
        g.f.funcletPad = topCpi
        let exn = g.getWasmException(topCpi, g.nn("top.exn"))
        discard g.callCompilerProc("unhandledException", [exn], noInvoke = true)
        discard g.b.buildUnreachable()
        g.f.funcletPad = nil

        g.b.positionAndMoveToEnd(cur)
        g.genEntryCalls(isCMain, topDispatch)
        discard g.b.buildBr(g.section(f, secReturn))
      else:
        g.genEntryCalls(isCMain, nil)
        discard g.b.buildBr(g.section(f, secReturn))

    g.withBlock(g.section(f, secReturn)):
      if g.d != nil:
        let dl = g.lc.dIBuilderCreateDebugLocation(1, 1, f.ds, nil)
        g.b.setCurrentDebugLocation2(dl)

      if isCMain:
        let pr = g.m.getNamedGlobal("nim_program_result")
        let ret =
          if pr != nil:
            # Unfortunately, the program result is wrongly declared as an int
            let prl = g.buildLoad2(pr.globalGetValueType(), pr)
            g.buildTruncOrExt(prl, g.cintTy, true)
          else:
            g.constCInt(0)
        discard g.b.buildRet(ret)
      else:
        # A standalone `_start` must terminate via exit(): falling off the
        # end leaves a garbage process exit status. In reality, it should exit
        # via a system call so that it doesn't depend on C to provide exit - hm.
        if isEntryPoint:
          let pr = g.m.getNamedGlobal("nim_program_result")

          # "exit" / "rawQuit" parameter types are a bit all over the place
          # depending on platform - in reality, we should be using a syscall for
          # this but then it starts depending on the OS, how it should be done
          var exitFn = g.m.getNamedFunction("exit")
          if exitFn == nil:
            exitFn = g.m.addFunction("exit", llvm.functionType(g.voidTy, [g.cintTy]))
            exitFn.addFuncAttribute(g.attrNoReturn)

          let
            exitFnTy = exitFn.globalGetValueType()
            codeTy = exitFnTy.getParamTypes()[0]
            code =
              if pr != nil:
                g.buildTruncOrExt(
                  g.buildLoad2(pr.globalGetValueType(), pr), codeTy, true
                )
              else:
                codeTy.constInt(0, llvm.False)

          discard g.b.buildCall2(exitFnTy, exitFn, [code], "")
          discard g.b.buildUnreachable()
        else:
          discard g.b.buildRetVoid()
    if g.d != nil:
      let dl = g.lc.dIBuilderCreateDebugLocation(1, 1, f.ds, nil)
      g.b.setCurrentDebugLocation2(dl)

    g.finalize()

proc loadBase(g: LLGen) =
  let base =
    g.config.prefixDir.string / "../../lib/nlvm/nlvmbase-$1-$2.ll" % [
      platform.CPU[g.config.target.targetCPU].name,
      platform.OS[g.config.target.targetOS].name,
    ]
  if fileExists(base):
    let m = parseIRInContext(g.lc, base)

    if g.m.linkModules2(m) != 0:
      g.config.internalError("module link failed")

proc runOptimizers(g: LLGen) =
  # New pass manager (PassBuilder): see llpassman.nim. With LTO the
  # module runs `lto-pre-link` and is written with a summary, so the
  # linker can optimize it together with the `-flto=full` C objects.
  if g.isWasmEH():
    runWasmEHPrepare(g.config, g.m, g.tm)
  runPassPipeline(g.config, g.m, g.tm, g.lto)

proc checkBpfRuntimeImports(g: LLGen) =
  if not g.config.isBpfTarget():
    return

  var f = g.m.getFirstFunction()
  while f != nil:
    if f.countBasicBlocks() == 0 and
        $f.getValueName() in [
          "malloc", "calloc", "realloc", "free", "memalign", "posix_memalign", "memcpy",
          "memmove", "memset",
        ]:
      g.config.internalError(
        "BPF programs cannot use Nim runtime function '" & $f.getValueName & "'"
      )
    f = f.getNextFunction()

proc writeOutput(g: LLGen, project: string) =
  let ext =
    if optCompileOnly in g.config.globalOptions:
      ".ll"
    elif optNoLinking in g.config.globalOptions:
      ".o"
    else:
      ""

  let outFile = g.config.getOutFile(g.config.outFile, ext)

  g.runOptimizers()
  g.checkBpfRuntimeImports()

  var err: cstring
  if g.config.isBpfTarget() and g.m.getNamedGlobal("LICENSE") == nil:
    let license = g.config.getConfigVar("nlvm.bpf.license", "")
    if license.len > 0:
      let
        init = g.lc.constStringInContext(license)
        licenseGlobal = g.m.addGlobal(init.typeOfX(), "LICENSE")
      licenseGlobal.setGlobalConstant(llvm.True)
      licenseGlobal.setInitializer(init)
      licenseGlobal.setSection("license")

  if optCompileOnly in g.config.globalOptions:
    if g.m.printModuleToFile(outfile.string, cast[cstringArray](addr(err))) != 0:
      g.config.internalError($err)
    return

  let ofile =
    if optNoLinking in g.config.globalOptions:
      outFile.string
    else:
      g.config.completeCFilePath(AbsoluteFile(project & ".o")).string

  if g.lto != ltoNone:
    # Full LTO: emit bitcode, not an object. The builtin linkers
    # (see lllink) compile C sources with -flto=full as well and
    # link with --lto=full --lto-O<n>, so the Nim and C code are
    # optimized together in the post-link pipeline. The writer must
    # emit a module summary (nimWriteLTBitcodeToFile); plain
    # writeBitcodeToFile output is rejected by ld.lld --lto=full.
    if llvm.nimWriteLTBitcodeToFile(g.m, ofile) != 0:
      g.config.internalError("Could not write output to " & ofile)
      return
  else:
    if llvm.targetMachineEmitToFile(
      g.tm, g.m, ofile, llvm.ObjectFile, cast[cstringArray](addr(err))
    ) != 0:
      g.config.internalError($err)
      return

  if optNoLinking in g.config.globalOptions:
    return

  if g.config.selectedGC == gcBoehm:
    g.config.cLinkedLibs.add("gc")

  g.config.addExternalFileToLink(ofile.AbsoluteFile)

  lllink(g.config, g.tm.triple, g.lto)

proc genForwardedProcs(g: LLGen) =
  # Forward declared proc:s lack bodies when first encountered, so they're given
  # a second pass here
  # Note: ``genFunctionWithBody`` may add to ``forwardedProcs``
  var todo: seq[PSym]
  while g.forwardedProcs.len > 0:
    let prc = g.forwardedProcs.pop()

    if sfForward in prc.flags:
      todo.add prc
      continue

    let
      ms = getModule(prc)
      m = g.modules[ms.position]

    g.withModule(m):
      discard g.genFunctionWithBody(prc)

  g.forwardedProcs = todo

proc runModule(g: LLGen, m: llvm.ModuleRef, fcns: openArray[string]) =
  # JIT (nimscript) modules previously went to ORC unoptimized. Run the
  # same new-pass-manager pipeline as the AOT path first.
  runPassPipeline(g.config, m, g.tm, ltoNone)
  let mainJD = orcLLJITGetMainJITDylib(g.orc)

  var tsCtx = orcCreateNewThreadSafeContext()
  let tsm = orcCreateNewThreadSafeModule(m, tsCtx)

  orcDisposeThreadSafeContext(tsCtx)
  let err = orcLLJITAddLLVMIRModule(g.orc, mainJD, tsm)
  if not err.isNil:
    g.config.internalError($err.getErrorMessage)
    orcDisposeThreadSafeModule(tsm)

  for name in fcns:
    var main: OrcJITTargetAddress
    let err = orcLLJITLookup(g.orc, addr main, name)
    if not err.isNil:
      g.config.internalError($err.getErrorMessage)
    cast[proc() {.cdecl.}](main)()

proc handleProcGlobals(g: LLGen, m: LLModule) =
  if g.graph.procGlobals.len == 0:
    return

  # Order is important here: when called recursively below, those inits must
  # happen before the inits that caused the recursive call!
  let pre = g.f.sections[secPreinit]
  g.f.sections[secPreinit] = appendBasicBlockInContext(g.lc, g.f.f, g.nn($secPreinit))

  if g.f.sections[secLastPreinit] == nil:
    g.f.sections[secLastPreinit] = g.f.sections[secPreinit]

  g.withBlock(g.f.sections[secPreinit]):
    var procGlobals: seq[PNode] = move g.graph.procGlobals

    for i in 0 ..< procGlobals.len:
      var transformedN = procGlobals[i]
      if sfInjectDestructors in m.sym.flags:
        transformedN = injectDestructorCalls(g.graph, g.idgen, m.sym, transformedN)
      g.genNode(transformedN)

      handleProcGlobals(g, m)
    if pre != nil:
      discard g.b.buildBr(pre)

proc myProcess(b: PPassContext, n: PNode): PNode =
  let
    m = LLModule(b)
    g = m.g

  if g.config.skipCodegen(n) and not g.interactive():
    return n

  p("Process", n, 0)
  var transformedN = transformStmt(g.graph, g.idgen, m.sym, n)
  if sfInjectDestructors in m.sym.flags:
    transformedN = injectDestructorCalls(g.graph, g.idgen, m.sym, transformedN)

  # The main module's `main` proc is passed to the pipeline individually (the
  # module body itself is empty) - remember it so the generated entry point
  # can call it, like the C backend's main template does.
  if sfMainModule in m.sym.flags and n.kind in {nkProcDef, nkFuncDef}:
    let s = n[namePos].sym
    if s.name.s == "main" and s.skipGenericOwner.kind == skModule:
      g.mainProc = s

  g.withModule(m):
    let initFunc = g.getInitFunc()
    g.withFunc(initFunc):
      # Process the code with any top-level stuff going to the init func
      g.b.positionBuilderAtEnd(g.section(g.f, secLastBody))
      g.debugUpdateLoc(n)

      g.f.options = g.config.options
      g.genNode(transformedN)

      g.f.sections[secLastBody] = g.b.getInsertBlock()

      g.handleProcGlobals(m)

  if g.interactive() and g.init.sections[secBody].getFirstInstruction() != nil and
      m.sym.name.s == "stdin":
    # When we've reached the stdin module, it means we're processing the
    # prompt line - every time there's some new "top-level" code, we'll flush it
    # to orc
    g.withModule(m):
      g.withFunc(g.init):
        g.withBlock(g.section(g.init, secReturn)):
          discard g.b.buildRetVoid()
        g.finalize()
        g.inits.add(g.init.f)

        g.init = nil

    g.loadBase()

    let
      inits = g.inits.mapIt($it.getValueName())
      lm = g.m
      lc = lm.getModuleDataLayout()

    # When the llvm module ownership is transferred to ORC, all cached values
    # become invalid
    g.inits.reset()
    g.nodeInfos.reset()
    g.typeInfos.reset()
    g.typeInfosV2.reset()
    g.strings.reset()
    g.cstrings.reset()

    g.round += 1
    g.m = moduleCreateWithNameInContext(
      cstring("." & m.sym.name.s & ".m." & $g.round), g.lc
    )

    g.m.setModuleDataLayout(lc)
    # g.m.setTarget(tmpm.getTarget())

    g.runModule(lm, inits)

  n

proc myClose(graph: ModuleGraph, b: PPassContext, n: PNode): PNode =
  if b == nil:
    return n

  let
    m = LLModule(b)
    g = m.g
    s = m.sym

  if sfCompileToCpp in s.flags:
    g.config.internalError("Compile-to-c++ not supported (did you use importcpp?)")

  if sfMainModule in s.flags:
    if {optGenStaticLib, optGenDynLib, optNoMain} * graph.config.globalOptions == {}:
      for i in countdown(high(graph.globalDestructors), 0):
        n.add graph.globalDestructors[i]

  if graph.config.skipCodegen(n) and not g.interactive():
    return n

  p("Close", n, 0)

  result = myProcess(b, n)

  if sfSystemModule in s.flags or g.systemDone:
    # When compiling nimrtl we end up with circular references within the system
    # module - to work around this, exported symbols are generated only once
    # all of system has been processed! See also lfExportLib handling.
    g.genForwardedProcs()
    g.systemDone = true

  if g.init != nil:
    let hasBody = g.init.sections.anyIt(it != nil and it.getFirstInstruction() != nil)
    if hasBody:
      if g.config.isBpfTarget():
        # BPF has no process startup hook. Keeping module init functions would
        # retain Nim runtime/TLS code that the BPF backend cannot select.
        # TODO call on first access?
        g.init.f.deleteFunction()
      else:
        g.withModule(m):
          g.withFunc(g.init):
            g.withBlock(g.section(g.init, secReturn)):
              discard g.b.buildRetVoid()
            g.finalize()

        if sfSystemModule in s.flags:
          g.inits.insert(g.init.f, 0)
        else:
          g.inits.add(g.init.f)
    else:
      deleteFunction(g.init.f)

    g.init = nil

  if sfMainModule notin s.flags:
    return

  g.withModule(m):
    generateIfMethodDispatchers(graph, g.idgen)
    for x in getDispatchers(graph):
      discard g.genFunctionWithBody(x)

  for m in g.markerBody:
    g.genMarkerProcBody(m[0], m[1])
  g.markerBody.setLen(0)

  for m in g.gcRoots:
    g.genGcRegistrar(m.sym, m.v)

  if not g.config.isBpfTarget():
    g.genMain()

  # Emit a stub definition of the wasm personality function so the linker
  # doesn't strip the EH code (the function is name-classified only, never
  # actually called with a catch-all catchpad [null]). Runs after genMain:
  # the top-level EH wrapper there can be the only user of the personality
  # (e.g. a program with a bare top-level `raise` and no try/except anywhere).
  if g.isWasmEH() and g.wasmPersonalityFn != nil:
    let pf = g.newLLFunc(g.wasmPersonalityFn, nil)
    let pb = appendBasicBlockInContext(g.lc, pf.f, "entry")
    g.withFunc(pf):
      g.withBlock(pb):
        discard g.b.buildRet(llvm.constInt(g.int32Ty, 0.culonglong, llvm.False))
    g.wasmPersonalityFn.setLinkage(llvm.WeakAnyLinkage)

  if not g.registrar.isNil:
    g.withFunc(g.registrar):
      if g.f.ds != nil:
        let dl = g.lc.dIBuilderCreateDebugLocation(1, 1, g.f.ds, nil)
        g.b.setCurrentDebugLocation2(dl)

      g.finalize()

  if g.ctors.len > 0 and not g.config.isBpfTarget():
    let
      ctorsInit =
        g.ctors.mapIt(g.lc.constStructInContext([g.constInt32(65535), it, g.nullPtr]))
      ctorsType = ctorsInit[0].typeOfX()
      ctorsArrayType = llvm.arrayType(ctorsType, ctorsInit.len.uint32)
      ctors = g.m.addGlobal(ctorsArrayType, "llvm.global_ctors")

    ctors.setLinkage(llvm.AppendingLinkage)
    ctors.setInitializer(llvm.constArray(ctorsType, ctorsInit))

  if g.used.len > 0:
    let
      usedType = g.ptrTy
      usedArrayType = llvm.arrayType(usedType, g.used.len.uint32)
      used = g.m.addGlobal(usedArrayType, "llvm.used")

    used.setLinkage(llvm.AppendingLinkage)
    used.setInitializer(llvm.constArray(usedType, g.used))
    used.setSection("llvm.metadata")

  if not g.config.isBpfTarget():
    g.loadBase()
  else:
    let
      entryName = g.config.getConfigVar("nlvm.bpf.entry", "")
      sectionName = g.config.getConfigVar("nlvm.bpf.section", "")
      entry = g.m.getNamedFunction(entryName)
    if entry == nil or entry.countBasicBlocks() == 0 or
        $entry.getSection() != sectionName:
      g.config.internalError(
        "BPF entry '" & entryName &
          "' was not found as an exported main-module procedure"
      )

  if g.d != nil:
    g.d.dIBuilderFinalize()
    g.d.disposeDIBuilder()
    g.d = nil

  if optWasNimscript in g.config.globalOptions:
    g.runModule(g.m, ["main"])
  else:
    g.writeOutput(changeFileExt(g.config.projectFull, "").string)
    g.m.disposeModule()

proc myOpen(graph: ModuleGraph, s: PSym, idgen: IdGenerator): PPassContext =
  # In the C generator, a separate C file is generated for every module,
  # but the rules governing what goes into which module are shrouded by a
  # layer of globals and conditionals.
  # Rather than deciphering all that, we simply generate a single module
  # with all the code in it, like the JS generator does.

  if graph.backend == nil:
    # LTO needs the builtin linkers, which drive `ld.lld`/`wasm-ld`
    # directly. `lld-link` (ccVcc/ccClangCl) has no LTCG support in
    # this LLVM, and an external linker cannot be told to run the
    # post-link pipeline, so LTO is disabled for both.
    let ltoCapable =
      graph.config.useBuiltinLinker() and graph.config.cCompiler notin {
        ccVcc, ccClangCl
      }
    var lto =
      if ltoCapable and {optOptimizeSize, optOptimizeSpeed} * graph.config.options != {} and
          not graph.config.isWasmEH():
        ltoFull
      else:
        # Wasm EH: LTO inlines raising calls into try bodies and drops the
        # try_table that would catch the throw, so release builds trap in
        # _Unwind_RaiseException (llvm/llvm-project#256959). Wasm
        # targets never use LTO.
        ltoNone

    # Initialize LLVM
    initializeAllAsmPrinters()
    initializeAllTargets()
    initializeAllTargetInfos()
    initializeAllTargetMCs()

    block: # Handle llvm command line arguments
      var llvmArgs = @["nlvm"]
      for v in commandLineParams():
        let c = v.normalize()
        if c.startsWith("--llvm-"):
          llvmArgs.add(c[6 ..^ 1])

      # Hack: pass --passc flags to llvm - this doesn't capture flags put in
      # {.passc: ....} in modules because these do not register in the AST
      # ... and those from other compile option sources - this parsing might
      # be removed down the line if a more ambitious parsing regime is
      # implemented
      for c in @[graph.config.compileOptions] & graph.config.compileOptionsCmd:
        for part in parseCmdLine(c):
          # Hack that translates common "clang" flags to their llvm equivalents
          # - this needs updating eventually - it's neither complete nor sustainable
          if part.len == 0:
            continue

          if part == "-flto" or part.startsWith("-flto=full") or
              part.startsWith("-flto=thin"):
            # Wasm EH must never use LTO: the post-link pipeline drops
            # the try_table that would catch the throw, so exceptions
            # escape to the top level (llvm/llvm-project#256959,
            # reproduced with --passc:-flto on wasm32). This applies
            # to explicit -flto too, not just the --opt auto-enable.
            if graph.config.isWasmEH():
              graph.config.message(
                s.info,
                hintUser,
                "LTO is disabled for WebAssembly exception handling " &
                  "(llvm/llvm-project#256959); ignoring " & part,
              )
            elif ltoCapable:
              if part.startsWith("-flto=thin"):
                # ThinLTO is blocked by the LLVM-C API (see llpassman);
                # fall back to full LTO rather than emit bitcode that
                # the linker would reject.
                graph.config.message(
                  s.info, hintUser,
                  "ThinLTO (-flto=thin) is not supported yet; using full LTO",
                )
              lto = ltoFull
          elif part.startsWith("-fno-lto"):
            lto = ltoNone

          if part.startsWith("-march="):
            llvmArgs.add("-mcpu=" & part[7 ..^ 1])
          else:
            llvmArgs.add(part)

      if graph.config.isWasmEH():
        # WebAssembly only supports the funclet EH model; enable its pipeline.
        # Emit the standardized exception-handling proposal (try_table /
        # throw_ref / ...).
        llvmArgs.add("-mattr=+exception-handling")
        llvmArgs.add("-wasm-use-legacy-eh=false")
        llvmArgs.add("-wasm-enable-eh")
        llvmArgs.add("-exception-model=wasm")

      if llvmArgs.len() > 1:
        let arr = allocCStringArray(llvmArgs)
        defer:
          deallocCStringArray(arr)

        parseCommandLineOptions(llvmArgs.len.cint, arr, "")

    if graph.config.isBpfTarget():
      # Kernel loaders consume ELF objects rather than LLVM LTO bitcode.
      lto = ltoNone

    # If `--nlvm.target` is set, use that - otherwise, try to construct a triple
    # from cpu/os options.
    #
    # `--nlvm.abi` allows adding an ABI tag, like `musl`, in that case.
    let target = normalizeTargetTriple(graph.config.toTriple())

    if graph.config.target.hostOS != graph.config.target.targetOS or
        graph.config.target.hostCPU != graph.config.target.targetCPU:
      # If we're cross-compiling, force `clang` for now
      if graph.config.cCompiler != ccClang:
        graph.config.message(
          s.info, hintUser, "Cross-compiling for " & target & ", switching to clang"
        )

        graph.config.cCompiler = ccClang
      else:
        graph.config.message(s.info, hintUser, "Cross-compiling for " & target)

      graph.config.compileOptionsCmd.add " --target=" & target
      graph.config.linkOptionsCmd.add " --target=" & target

    var
      tr: llvm.TargetRef
      targetError: cstring
    if getTargetFromTriple(target, addr(tr), cast[cstringArray](addr(targetError))) !=
        llvm.False:
      let errorMessage = $targetError
      llvm.disposeMessage(targetError)
      graph.config.internalError(
        s.info, "Unsupported LLVM target '" & target & "': " & errorMessage
      )

    # PIC/PIE is used by default when linking on certain platforms to enable address space randomization:
    # https://stackoverflow.com/q/43367427
    let
      reloc = if graph.config.isBpfTarget(): llvm.RelocDefault else: llvm.RelocPIC
      # Keep code generation in step with the IR pipeline (llpassman).
      cgl = codeGenOptLevel(optLevelFromConfig(graph.config))
      tm = nimCreateTargetMachine(tr, target, cgl, reloc, llvm.CodeModelDefault)
      g = newLLGen(graph, idgen, target, tm, lto)

    graph.backend = g

  let g = LLGen(graph.backend)

  if g.modules.len <= s.position:
    g.modules.setLen(s.position + 1)

  g.modules[s.position] = LLModule(g: LLGen(graph.backend), sym: s)
  g.modules[s.position]

const llgenPass* = makePass(myOpen, myProcess, myClose)
