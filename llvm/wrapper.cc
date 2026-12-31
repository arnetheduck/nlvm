#include "llvm/Analysis/ModuleSummaryAnalysis.h"
#include "llvm/Bitcode/BitcodeWriterPass.h"
#include "llvm/IR/BasicBlock.h"
#include "llvm/IR/Constants.h"
#include "llvm/IR/DIBuilder.h"
#include "llvm/IR/DebugInfo.h"
#include "llvm/IR/Instructions.h"
#include "llvm/IR/Module.h"
#include "llvm/IR/PassManager.h"
#include "llvm/Support/FileSystem.h"
#include "llvm/Support/raw_os_ostream.h"

#include "llvm/Support/CodeGen.h"
#include "llvm/Support/CommandLine.h"
#include "llvm/Support/LLVMDriver.h"

#include "llvm/CodeGen/CommandFlags.h"
#include "llvm/CodeGen/MachineFunctionPass.h"
#include "llvm/CodeGen/WinEHPrepare.h"
#include "llvm/MC/TargetRegistry.h"
#include "llvm/Passes/PassBuilder.h"
#include "llvm/Target/CodeGenCWrappers.h"
#include "llvm/Target/TargetMachine.h"

#include "lld/Common/Driver.h"

#include "llvm-c/Core.h"
#include "llvm-c/TargetMachine.h"
#include "llvm-c/Types.h"

using namespace llvm;

typedef DIBuilder *LLVMNimDIBuilderRef;

template <typename DIT> inline DIT *unwrapDIPtr(LLVMMetadataRef Ref) {
  return (DIT *)(Ref ? unwrap<MDNode>(Ref) : nullptr);
}

static MDNode *extractMDNode(MetadataAsValue *MAV) {
  Metadata *MD = MAV->getMetadata();
  assert((isa<MDNode>(MD) || isa<ConstantAsMetadata>(MD)) &&
         "Expected a metadata node or a canonicalized constant");

  if (MDNode *N = dyn_cast<MDNode>(MD))
    return N;

  return MDNode::get(MAV->getContext(), MD);
}

using LLVMNimDIFlags = uint32_t;

extern "C" void LLVMNimDICompositeTypeSetTypeArray(LLVMNimDIBuilderRef Builder,
                                                   LLVMMetadataRef CompositeTy,
                                                   LLVMMetadataRef TyArray) {
  DICompositeType *Tmp = unwrapDIPtr<DICompositeType>(CompositeTy);
  Builder->replaceArrays(Tmp, DINodeArray(unwrap<MDTuple>(TyArray)));
}

extern "C" void LLVMNimSetMetadataGlobal(LLVMValueRef Global, unsigned KindID,
                                         LLVMValueRef Val) {
  MDNode *N = Val ? extractMDNode(unwrap<MetadataAsValue>(Val)) : nullptr;

  unwrap<GlobalObject>(Global)->setMetadata(KindID, N);
}

LLD_HAS_DRIVER(elf)
extern "C" bool LLVMNimLLDLinkElf(const char **args, size_t arg_count) {
  ArrayRef<const char *> array_ref_args(args, arg_count);
  return lld::elf::link(array_ref_args, llvm::outs(), llvm::errs(), false,
                        false);
}

LLD_HAS_DRIVER(wasm)
extern "C" bool LLVMNimLLDLinkWasm(const char **args, size_t arg_count) {
  ArrayRef<const char *> array_ref_args(args, arg_count);
  return lld::wasm::link(array_ref_args, llvm::outs(), llvm::errs(), false,
                         false);
}

LLD_HAS_DRIVER(coff)
extern "C" bool LLVMNimLLDLinkCoff(const char **args, size_t arg_count) {
  ArrayRef<const char *> array_ref_args(args, arg_count);
  return lld::coff::link(array_ref_args, llvm::outs(), llvm::errs(), false,
                         false);
}

LLD_HAS_DRIVER(mingw)
extern "C" bool LLVMNimLLDLinkMingw(const char **args, size_t arg_count) {
  ArrayRef<const char *> array_ref_args(args, arg_count);
  return lld::mingw::link(array_ref_args, llvm::outs(), llvm::errs(), false,
                          false);
}

static codegen::RegisterCodeGenFlags CGF;

static Target *unwrap(LLVMTargetRef P) { return reinterpret_cast<Target *>(P); }
static LLVMTargetMachineRef wrap(const TargetMachine *P) {
  return reinterpret_cast<LLVMTargetMachineRef>(const_cast<TargetMachine *>(P));
}

extern "C" LLVMTargetMachineRef
LLVMNimCreateTargetMachine(LLVMTargetRef T, const char *TT,
                           LLVMCodeGenOptLevel Level, LLVMRelocMode Reloc,
                           LLVMCodeModel CodeModel) {
  // This function is needed to register and use the common codegen flags -
  // in particular when using lld which doesn't support mixed `.ctors` and
  // `.init_array` sections and is made to work by using `.init_array`
  // alone

  std::optional<Reloc::Model> RM;
  switch (Reloc) {
  case LLVMRelocStatic:
    RM = Reloc::Static;
    break;
  case LLVMRelocPIC:
    RM = Reloc::PIC_;
    break;
  case LLVMRelocDynamicNoPic:
    RM = Reloc::DynamicNoPIC;
    break;
  case LLVMRelocROPI:
    RM = Reloc::ROPI;
    break;
  case LLVMRelocRWPI:
    RM = Reloc::RWPI;
    break;
  case LLVMRelocROPI_RWPI:
    RM = Reloc::ROPI_RWPI;
    break;
  default:
    break;
  }

  bool JIT;
  std::optional<CodeModel::Model> CM = unwrap(CodeModel, JIT);

  CodeGenOptLevel OL;
  switch (Level) {
  case LLVMCodeGenLevelNone:
    OL = CodeGenOptLevel::None;
    break;
  case LLVMCodeGenLevelLess:
    OL = CodeGenOptLevel::Less;
    break;
  case LLVMCodeGenLevelAggressive:
    OL = CodeGenOptLevel::Aggressive;
    break;
  default:
    OL = CodeGenOptLevel::Default;
    break;
  }

  TargetOptions opt = codegen::InitTargetOptionsFromCodeGenFlags(Triple(TT));
  // Wasm EH: the -exception-model=wasm and -wasm-enable-eh options are not
  // parsed by the C API's parseCommandLineOptions (unknown clang flags cause
  // the parser to fail before reaching them). Set the exception model
  // directly for wasm targets.
  Triple TheTriple(TT);
  if (TheTriple.isWasm())
    opt.ExceptionModel = ExceptionHandling::Wasm;
  return wrap(unwrap(T)->createTargetMachine(TheTriple, codegen::getCPUStr(),
                                             codegen::getFeaturesStr(), opt, RM,
                                             CM, OL, JIT));
}

// Attach a "funclet" operand bundle to a call/invoke, pointing at the given
// funclet pad (catchpad/cleanuppad token). Required by the WebAssembly funclet
// EH pipeline: WinEHPrepare::removeImplausibleInstructions deletes any
// non-intrinsic call inside a funclet region that lacks a matching bundle.
// Returns the (possibly new) call: adding a bundle to a call that lacks one
// clones it and erases the original, so the caller must use the returned
// value, not the one it passed in.
extern "C" LLVMValueRef LLVMNimSetFuncletBundle(LLVMValueRef Call,
                                               LLVMValueRef Pad) {
  auto *CB = llvm::unwrap<llvm::CallBase>(Call);
  llvm::OperandBundleDef OB("funclet",
                            llvm::ArrayRef<llvm::Value *>(
                                {llvm::unwrap<llvm::Value>(Pad)}));
  auto *NewCall = llvm::CallBase::addOperandBundle(
      CB, llvm::LLVMContext::OB_funclet, OB, CB->getIterator());
  if (NewCall != CB) {
    NewCall->copyMetadata(*CB);
    CB->replaceAllUsesWith(NewCall);
    CB->eraseFromParent();
  }
  return wrap(NewCall);
}

extern "C" int LLVMNimWriteLTBitcodeToFile(LLVMModuleRef MRef,
                                            const char *Path) {
  // Write bitcode prepared for full LTO, mirroring clang's
  // EmitAssemblyHelper regular-LTO path (BackendUtil.cpp): set the
  // ThinLTO/EnableSplitLTOUnit/UnifiedLTO module flags and emit the
  // module summary index via BitcodeWriterPass. Plain
  // LLVMWriteBitcodeToFile writes no summary, and ld.lld --lto=full
  // rejects such modules as incompatible (unified LTO is mandatory
  // in LLVM 23); the `lto-pre-link` pipeline alone does not restore
  // the summary either.
  Module *M = reinterpret_cast<Module *>(MRef);
  if (!M->getModuleFlag("ThinLTO"))
    M->addModuleFlag(Module::Error, "ThinLTO", uint32_t(0));
  if (!M->getModuleFlag("EnableSplitLTOUnit"))
    M->addModuleFlag(Module::Error, "EnableSplitLTOUnit", uint32_t(1));
  if (!M->getModuleFlag("UnifiedLTO"))
    M->addModuleFlag(Module::Error, "UnifiedLTO", uint32_t(1));

  std::error_code EC;
  raw_fd_ostream OS(Path, EC, sys::fs::OF_None);
  if (EC)
    return 1;

  ModulePassManager MPM;
  MPM.addPass(BitcodeWriterPass(OS, false, /*EmitSummaryIndex=*/true));
  // Register the full analysis set and cross-register the proxies,
  // mirroring LLVMRunPasses: ModuleSummaryIndexAnalysis queries
  // PassInstrumentationAnalysis and the inner analysis managers.
  LoopAnalysisManager LAM;
  FunctionAnalysisManager FAM;
  CGSCCAnalysisManager CGAM;
  ModuleAnalysisManager MAM;
  PassBuilder PB;
  PB.registerLoopAnalyses(LAM);
  PB.registerFunctionAnalyses(FAM);
  PB.registerCGSCCAnalyses(CGAM);
  PB.registerModuleAnalyses(MAM);
  PB.crossRegisterProxies(LAM, FAM, CGAM, MAM);
  MPM.run(*M, MAM);
  return 0;}

extern "C" void LLVMNimSetFunctionAttributes(LLVMValueRef FV) {
  auto F = unwrap<llvm::Function>(FV);

  codegen::setFunctionAttributes(*F, codegen::getCPUStr(),
                                 codegen::getFeaturesStr());
}

int clang_main(int Argc, char **Argv, const llvm::ToolContext &ToolContext);

extern "C" int LLVMNimClangMain(int argc, char **argv) {
  // If argv[0] starts with '-cc1', we're a child process forked by clang.
  // In this case, skip Nim's command-line parsing and call clang_main directly
  // with the original arguments to avoid parseopt splitting short options.
  return clang_main(argc, argv, {argv[0], nullptr, false});
}

// Run WinEHPrepare with DemoteCatchSwitchPHIOnly=true on all functions in
// the module. This is needed for wasm EH: the catchswitch instruction is not
// lowered by SelectionDAG, so it must be removed before ISel. The C API's
// runPasses can't pass parameters to function passes, so we call the pass
// directly here.
extern "C" void LLVMNimRunWinEHPassDemoteCatchSwitch(LLVMModuleRef M) {
  auto *Mod = llvm::unwrap(M);
  llvm::WinEHPreparePass P(/*DemoteCatchSwitchPHIOnly=*/true);
  llvm::FunctionAnalysisManager FAM;
  for (auto &F : *Mod) {
    if (!F.isDeclaration())
      P.run(F, FAM);
  }
}
