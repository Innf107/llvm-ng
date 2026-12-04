{-# LANGUAGE GHC2024 #-}
{-# LANGUAGE CApiFFI #-}
{-# OPTIONS_GHC -Wno-missing-export-lists #-}
{-# OPTIONS_GHC -optc -Wno-discarded-qualifiers #-}
-- Workaround for https://gitlab.haskell.org/ghc/ghc/-/issues/26852
{-# OPTIONS_GHC -optc -Wno-incompatible-pointer-types #-}

module LLVM.FFI.Missing where

import Data.Word (Word64)
import Foreign (FinalizerPtr)
import Foreign.C (CInt (..), CSize (..), CString, CUInt (..))
import Foreign.Ptr (Ptr)
import LLVM.FFI.Core qualified as Raw
import LLVM.FFI.Target qualified as Raw
import LLVM.Internal.Wrappers

foreign import capi unsafe "llvm-c/Core.h LLVMPrintModuleToFile"
    printModuleToFile ::
        Raw.ModuleRef -> CString -> Ptr CString -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMDumpModule"
    dumpModule ::
        Raw.ModuleRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMPrintModuleToString"
    printModuleToString ::
        Raw.ModuleRef -> IO CString

foreign import capi unsafe "llvm-c/Core.h LLVMPositionBuilderBeforeDbgRecords"
    positionBuilderBeforeDbgRecords ::
        Raw.BuilderRef -> Raw.BasicBlockRef -> Raw.ValueRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMPositionBuilderBeforeInstrAndDbgRecords"
    positionBuilderBeforeInstrAndDbgRecords ::
        Raw.BuilderRef -> Raw.ValueRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMSetArgOperand"
    setArgOperand ::
        Raw.ValueRef -> CUInt -> Raw.ValueRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMSetAtomicSingleThread"
    setAtomicSingleThread :: Raw.ValueRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMSetAtomicSyncScopeID"
    setAtomicSyncScopeID :: Raw.ValueRef -> CUInt -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMSetCurrentDebugLocation2"
    setCurrentDebugLocation2 :: Raw.BuilderRef -> MetaDataRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMSetExact"
    setExact :: Raw.ValueRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetFastMathFlags"
    getFastMathFlags :: Raw.ValueRef -> IO RawFastMathFlags

foreign import capi unsafe "llvm-c/Core.h LLVMSetFastMathFlags"
    setFastMathFlags :: Raw.ValueRef -> RawFastMathFlags -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMSetIsDisjoint"
    setIsDisjoint :: Raw.ValueRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMSetNNeg"
    setNNeg :: Raw.ValueRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMSetNSW"
    setNSW :: Raw.ValueRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMSetNUW"
    setNUW :: Raw.ValueRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMSetParentCatchSwitch"
    setParentCatchSwitch :: Raw.ValueRef -> Raw.ValueRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMSetVolatile"
    setVolatile :: Raw.ValueRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMSetWeak"
    setWeak :: Raw.ValueRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetCurrentDebugLocation2"
    getCurrentDebugLocation2 :: Raw.BuilderRef -> IO MetaDataRef

foreign import capi unsafe "llvm-c/Core.h LLVMAddMetadataToInst"
    addMetadataToInst :: Raw.BuilderRef -> Raw.ValueRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMBuilderGetDefaultFPMathTag"
    builderGetDefaultFPMathTag :: Raw.BuilderRef -> IO MetaDataRef

foreign import capi unsafe "llvm-c/Core.h LLVMBuilderSetDefaultFPMathTag"
    builderSetDefaultFPMathTag :: Raw.BuilderRef -> MetaDataRef -> IO ()

-- This needs to use `ccall` instead of `capi` since the `Ptr OperandBundleRef` is represented as a `void**` and if we use
-- capi, that makes the c stub throw a type error because -Wincompatible-pointer-types only makes an exception for `void*`.
-- Passing `void**` to something that expects a `struct LLVMOpaqueOperatorBundle**` fails.
foreign import ccall unsafe "llvm-c/Core.h LLVMBuildCallBr"
    buildCallBr ::
        Raw.BuilderRef ->
        FunctionTypeRef ->
        Raw.ValueRef ->
        Raw.BasicBlockRef ->
        Raw.BasicBlockRef ->
        CUInt ->
        Ptr Raw.ValueRef ->
        CUInt ->
        Ptr OperandBundleRef ->
        CUInt ->
        CString ->
        IO Raw.ValueRef

foreign import ccall unsafe "llvm-c/Core.h LLVMBuildInvokeWithOperandBundles"
    buildInvokeWithOperandBundles ::
        Raw.BuilderRef ->
        FunctionTypeRef ->
        Raw.ValueRef ->
        Ptr Raw.ValueRef ->
        CUInt ->
        Raw.BasicBlockRef ->
        Raw.BasicBlockRef ->
        Ptr OperandBundleRef ->
        CUInt ->
        CString ->
        IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMBuildCleanupRet"
    buildCleanupRet ::
        Raw.BuilderRef ->
        Raw.ValueRef ->
        Raw.BasicBlockRef ->
        IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMBuildCatchRet"
    buildCatchRet ::
        Raw.BuilderRef ->
        Raw.ValueRef ->
        Raw.BasicBlockRef ->
        IO Raw.ValueRef

foreign import ccall unsafe "llvm-c/Core.h LLVMBuildCatchPad"
    buildCatchPad ::
        Raw.BuilderRef ->
        Raw.ValueRef ->
        Ptr Raw.ValueRef ->
        CUInt ->
        CString ->
        IO Raw.ValueRef

foreign import ccall unsafe "llvm-c/Core.h LLVMBuildCleanupPad"
    buildCleanupPad ::
        Raw.BuilderRef ->
        Raw.ValueRef ->
        Ptr Raw.ValueRef ->
        CUInt ->
        CString ->
        IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMBuildCatchSwitch"
    buildCatchSwitch ::
        Raw.BuilderRef ->
        Raw.ValueRef ->
        Raw.BasicBlockRef ->
        CUInt ->
        CString ->
        IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetNumClauses"
    getNumClauses ::
        Raw.ValueRef ->
        IO CUInt

foreign import capi unsafe "llvm-c/Core.h LLVMGetClause"
    getClause ::
        Raw.ValueRef ->
        CUInt ->
        IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMAddClause"
    addClause ::
        Raw.ValueRef ->
        Raw.ValueRef ->
        IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMIsCleanup"
    isCleanup ::
        Raw.ValueRef ->
        IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMSetCleanup"
    setCleanup ::
        Raw.ValueRef ->
        Raw.Bool ->
        IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMAddHandler"
    addHandler ::
        Raw.ValueRef ->
        Raw.BasicBlockRef ->
        IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetNumHandlers"
    getNumHandlers ::
        Raw.ValueRef ->
        IO CUInt

foreign import ccall unsafe "llvm-c/Core.h LLVMGetNumHandlers"
    getHandlers ::
        Raw.ValueRef ->
        Ptr Raw.BasicBlockRef ->
        IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetArgOperand"
    getArgOperand ::
        Raw.ValueRef ->
        CUInt ->
        IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetParentCatchSwitch"
    getParentCatchSwitch ::
        Raw.ValueRef ->
        IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMBuildExactUDiv"
    buildExactUDiv ::
        Raw.BuilderRef ->
        Raw.ValueRef ->
        Raw.ValueRef ->
        CString ->
        IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetNUW"
    getNUW ::
        Raw.ValueRef ->
        IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMGetNSW"
    getNSW ::
        Raw.ValueRef ->
        IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMGetExact"
    getExact ::
        Raw.ValueRef ->
        IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMGetNNeg"
    getNNeg ::
        Raw.ValueRef ->
        IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMCanValueUseFastMathFlags"
    canValueUseFastMathFlags ::
        Raw.ValueRef ->
        IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMGetIsDisjoint"
    getIsDisjoint ::
        Raw.ValueRef ->
        IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMBuildMemSet"
    buildMemSet ::
        Raw.BuilderRef ->
        Raw.ValueRef ->
        Raw.ValueRef ->
        Raw.ValueRef ->
        CUInt ->
        IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMBuildMemCpy"
    buildMemCpy ::
        Raw.BuilderRef ->
        Raw.ValueRef ->
        CUInt ->
        Raw.ValueRef ->
        CUInt ->
        Raw.ValueRef ->
        IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMBuildMemMove"
    buildMemMove ::
        Raw.BuilderRef ->
        Raw.ValueRef ->
        CUInt ->
        Raw.ValueRef ->
        CUInt ->
        Raw.ValueRef ->
        IO Raw.ValueRef

foreign import ccall "llvm-c/Core.h LLVMBuildGEPWithNoWrapFlags"
    buildGEPWithNoWrapFlags ::
        Raw.BuilderRef ->
        Raw.TypeRef ->
        Raw.ValueRef ->
        Ptr Raw.ValueRef ->
        CUInt ->
        CString ->
        RawGEPNoWrapFlags ->
        IO Raw.ValueRef

foreign import capi "llvm-c/Core.h LLVMGetVolatile"
    getVolatile :: Raw.ValueRef -> IO Raw.Bool

foreign import capi "llvm-c/Core.h LLVMGetWeak"
    getWeak :: Raw.ValueRef -> IO Raw.Bool

foreign import capi "llvm-c/Core.h LLVMBuildAddrSpaceCast"
    buildAddrSpaceCast ::
        Raw.BuilderRef ->
        Raw.ValueRef ->
        Raw.TypeRef ->
        CString ->
        IO Raw.ValueRef

foreign import capi "llvm-c/Core.h LLVMBuildIntCast2"
    buildIntCast2 ::
        Raw.BuilderRef ->
        Raw.ValueRef ->
        Raw.TypeRef ->
        Raw.Bool ->
        CString ->
        IO Raw.ValueRef

foreign import ccall "llvm-c/Core.h LLVMBuildCallWithOperandBundles"
    buildCallWithOperandBundles ::
        Raw.BuilderRef ->
        FunctionTypeRef ->
        Raw.ValueRef ->
        Ptr Raw.ValueRef ->
        CUInt ->
        Ptr OperandBundleRef ->
        CUInt ->
        CString ->
        IO Raw.ValueRef

foreign import capi "llvm-c/Core.h LLVMBuildFreeze"
    buildFreeze ::
        Raw.BuilderRef ->
        Raw.ValueRef ->
        CString ->
        IO Raw.ValueRef

foreign import capi "llvm-c/Core.h LLVMGetNumMaskElements"
    getNumMaskElements ::
        Raw.ValueRef ->
        IO CUInt

foreign import capi "llvm-c/Core.h LLVMGetUndefMaskElem"
    getUndefMaskElem ::
        IO CInt

foreign import capi "llvm-c/Core.h LLVMGetMaskValue"
    getMaskValue ::
        Raw.ValueRef ->
        CUInt ->
        IO CInt

foreign import capi "llvm-c/Core.h LLVMIsAtomicSingleThread"
    isAtomicSingleThread ::
        Raw.ValueRef ->
        IO Raw.Bool

foreign import capi "llvm-c/Core.h LLVMIsAtomic"
    isAtomic ::
        Raw.ValueRef ->
        IO Raw.Bool

foreign import capi "llvm-c/Core.h LLVMGetAtomicSyncScopeID"
    getAtomicSyncScopeID ::
        Raw.ValueRef ->
        IO CUInt

foreign import capi "llvm-c/Core.h LLVMBuildCall2"
    buildCall2 ::
        Raw.BuilderRef ->
        FunctionTypeRef ->
        Raw.ValueRef ->
        Ptr Raw.ValueRef ->
        CUInt ->
        CString ->
        IO Raw.ValueRef

foreign import capi "llvm-c/Core.h LLVMBuildICmp"
    buildICmp ::
        Raw.BuilderRef ->
        RawIntPredicate ->
        Raw.ValueRef ->
        Raw.ValueRef ->
        CString ->
        IO Raw.ValueRef

foreign import capi "llvm-c/Core.h LLVMBuildFCmp"
    buildFCmp ::
        Raw.BuilderRef ->
        RawRealPredicate ->
        Raw.ValueRef ->
        Raw.ValueRef ->
        CString ->
        IO Raw.ValueRef

foreign import capi "llvm-c/Core.h LLVMX86AMXTypeInContext"
    x86AMXTypeInContext ::
        Raw.ContextRef -> IO Raw.TypeRef

foreign import capi "llvm-c/Core.h LLVMTokenTypeInContext"
    tokenTypeInContext ::
        Raw.ContextRef -> IO Raw.TypeRef

foreign import capi "llvm-c/Core.h LLVMMetadataTypeInContext"
    metadataTypeInContext ::
        Raw.ContextRef -> IO Raw.TypeRef

foreign import ccall "llvm-c/Core.h LLVMTargetExtTypeInContext"
    targetExtTypeInContext ::
        Raw.ContextRef ->
        CString ->
        Ptr Raw.TypeRef ->
        CUInt ->
        Ptr CUInt ->
        CUInt ->
        IO Raw.TypeRef

foreign import capi "llvm-c/Core.h LLVMGetTargetExtTypeName"
    getTargetExtTypeName ::
        Raw.TypeRef -> IO CString

foreign import capi "llvm-c/Core.h LLVMGetTargetExtTypeNumTypeParams"
    getTargetExtTypeNumTypeParams ::
        Raw.TypeRef -> IO CUInt

foreign import capi "llvm-c/Core.h LLVMGetTargetExtTypeTypeParam"
    getTargetExtTypeTypeParam ::
        Raw.TypeRef ->
        CUInt ->
        IO Raw.TypeRef

foreign import capi "llvm-c/Core.h LLVMGetTargetExtTypeNumIntParams"
    getTargetExtTypeNumIntParams ::
        Raw.TypeRef -> IO CUInt

foreign import capi "llvm-c/Core.h LLVMGetTargetExtTypeIntParam"
    getTargetExtTypeIntParam ::
        Raw.TypeRef ->
        CUInt ->
        IO CUInt

foreign import capi unsafe "llvm-c/Core.h LLVMInt128TypeInContext"
    int128TypeInContext :: Raw.ContextRef -> IO Raw.TypeRef

foreign import capi unsafe "llvm-c/Core.h LLVMHalfTypeInContext"
    halfTypeInContext :: Raw.ContextRef -> IO Raw.TypeRef

foreign import capi unsafe "llvm-c/Core.h LLVMBFloatTypeInContext"
    bfloatTypeInContext :: Raw.ContextRef -> IO Raw.TypeRef

foreign import capi unsafe "llvm-c/Core.h LLVMIsInBounds"
    isInBounds :: Raw.ValueRef -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMSetIsInBounds"
    setIsInBounds :: Raw.ValueRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetGEPSourceElementType"
    getGEPSourceElementType :: Raw.ValueRef -> IO Raw.TypeRef

foreign import capi unsafe "llvm-c/Core.h LLVMContextShouldDiscardValueNames"
    contextShouldDiscardValueNames :: Raw.ContextRef -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMContextSetDiscardValueNames"
    contextSetDiscardValueNames :: Raw.ContextRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetDiagInfoDescription"
    getDiagInfoDescription :: DiagnosticInfoRef -> IO CString

foreign import capi unsafe "llvm-c/Core.h LLVMGetSyncScopeID"
    getSyncScopeId :: Raw.ContextRef -> CString -> CUInt -> IO CUInt

foreign import capi unsafe "llvm-c/Core.h LLVMCreateTypeAttribute"
    createTypeAttribute :: Raw.ContextRef -> Raw.AttributeKind -> Raw.TypeRef -> IO Raw.AttributeRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetTypeAttributeValue"
    getTypeAttributeValue :: Raw.AttributeRef -> IO Raw.TypeRef

-- foreign import capi unsafe "llvm-c/Core.h LLVMCreateConstantRangeAttribute"
--    createConstantRangeAttribute :: Raw.ContextRef -> CUInt -> CUInt -> Ptr CULLong -> Ptr CULLong -> IO Raw.AttributeRef

foreign import capi unsafe "llvm-c/Core.h LLVMIsTypeAttribute"
    isTypeAttribute :: Raw.AttributeRef -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMGetTypeByName2"
    getTypeByName2 :: Raw.ContextRef -> CString -> IO Raw.TypeRef

foreign import capi unsafe "llvm-c/Core.h LLVMAddGlobal"
    addGlobal :: Raw.ModuleRef -> Raw.TypeRef -> CString -> IO GlobalRef

foreign import capi unsafe "llvm-c/Core.h LLVMAddGlobalInAddressSpace"
    addGlobalInAddressSpace :: Raw.ModuleRef -> Raw.TypeRef -> CString -> CUInt -> IO GlobalRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetNamedGlobalWithLength"
    getNamedGlobalWithLength :: Raw.ModuleRef -> CString -> CSize -> IO GlobalRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetFirstGlobal"
    getFirstGlobal :: Raw.ModuleRef -> IO GlobalRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetLastGlobal"
    getLastGlobal :: Raw.ModuleRef -> IO GlobalRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetNextGlobal"
    getNextGlobal :: GlobalRef -> IO GlobalRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetPreviousGlobal"
    getPreviousGlobal :: GlobalRef -> IO GlobalRef

foreign import capi unsafe "llvm-c/Core.h LLVMDeleteGlobal"
    deleteGlobal :: GlobalRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetInitializer"
    getInitializer :: GlobalRef -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMSetInitializer"
    setInitializer :: GlobalRef -> Raw.ValueRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMIsThreadLocal"
    isThreadLocal :: GlobalRef -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMSetThreadLocal"
    setThreadLocal :: GlobalRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMIsExternallyInitialized"
    isExternallyInitialized :: GlobalRef -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMSetExternallyInitialized"
    setExternallyInitialized :: GlobalRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMIsGlobalConstant"
    isGlobalConstant :: GlobalRef -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMSetGlobalConstant"
    setGlobalConstant :: GlobalRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMConstStringInContext2"
    constStringInContext2 :: Raw.ContextRef -> CString -> CSize -> Raw.Bool -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMIsConstantString"
    isConstantString :: Raw.ValueRef -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMGetAsString"
    getAsString :: Raw.ValueRef -> Ptr CSize -> IO CString

foreign import capi unsafe "llvm-c/Core.h LLVMGetRawDataValues"
    getRawDataValues :: Raw.ValueRef -> Ptr CSize -> IO CString

foreign import capi unsafe "llvm-c/Core.h LLVMConstArray2"
    constArray2 :: Raw.TypeRef -> Ptr Raw.ValueRef -> Word64 -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMConstDataArray"
    constDataArray :: Raw.TypeRef -> CStringLenAsByteString -> CSize -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetAggregateElement"
    getAggregateElement :: Raw.ValueRef -> CUInt -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMConstantPtrAuth"
    constantPtrAuth :: Raw.ValueRef -> Raw.ValueRef -> Raw.ValueRef -> Raw.ValueRef -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMConstNSWNeg"
    constNSWNeg :: Raw.ValueRef -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMConstGEPWithNoWrapFlags"
    constGEPWithNoWrapFlags :: Raw.TypeRef -> Raw.ValueRef -> Ptr Raw.ValueRef -> CUInt -> RawGEPNoWrapFlags -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMConstAddrSpaceCast"
    constAddrSpaceCast :: Raw.ValueRef -> Raw.TypeRef -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetBlockAddressFunction"
    getBlockAddressFunction :: Raw.ValueRef -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetBlockAddressBasicBlock"
    getBlockAddressBasicBlock :: Raw.ValueRef -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMIsDeclaration"
    isDeclaration :: GlobalRef -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMGetLinkage"
    getLinkage :: GlobalRef -> IO RawLinkage

foreign import capi unsafe "llvm-c/Core.h LLVMSetLinkage"
    setLinkage :: GlobalRef -> RawLinkage -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetSection"
    getSection :: GlobalRef -> IO UnownedCString

foreign import capi unsafe "llvm-c/Core.h LLVMSetSection"
    setSection :: GlobalRef -> CString -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetVisibility"
    getVisibility :: GlobalRef -> IO RawVisibility

foreign import capi unsafe "llvm-c/Core.h LLVMSetVisibility"
    setVisibility :: GlobalRef -> RawVisibility -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetDLLStorageClass"
    getDLLStorageClass :: GlobalRef -> IO RawDLLStorageClass

foreign import capi unsafe "llvm-c/Core.h LLVMSetDLLStorageClass"
    setDLLStorageClass :: GlobalRef -> RawDLLStorageClass -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetUnnamedAddress"
    getUnnamedAddress :: GlobalRef -> IO RawUnnamedAddr

foreign import capi unsafe "llvm-c/Core.h LLVMSetUnnamedAddress"
    setUnnamedAddress :: GlobalRef -> RawUnnamedAddr -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGlobalGetValueType"
    globalGetValueType :: GlobalRef -> IO Raw.TypeRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetAlignment"
    getAlignment :: Raw.ValueRef -> IO CUInt

foreign import capi unsafe "llvm-c/Core.h LLVMSetAlignment"
    setAlignment :: Raw.ValueRef -> CUInt -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGlobalSetMetadata"
    globalSetMetadata :: GlobalRef -> CUInt -> MetaDataRef -> IO ()

-- TODO: somehow this function doesn't actually seem to exist for me?
-- It isn't mentioned in any of the recent release notes however (22, 21, 20, 19, 18, 17, 16)
-- foreign import capi unsafe "llvm-c/Core.h LLVMGlobalAddMetadata"
--    globalAddMetadata :: GlobalRef -> CUInt -> MetaDataRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGlobalEraseMetadata"
    globalEraseMetadata :: GlobalRef -> CUInt -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGlobalClearMetadata"
    globalClearMetadata :: GlobalRef -> IO ()

-- TODO: same problem as globalAddMetadata
-- foreign import capi unsafe "llvm-c/Core.h LLVMGlobalAddDebugInfo"
--     globalAddDebugInfo :: GlobalRef -> MetaDataRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGlobalCopyAllMetadata"
    globalCopyAllMetadata :: GlobalRef -> Ptr CSize -> IO ValueMetadataEntriesRef

-- We don't use this one as a finalizer so it is okay to wrap it as a regular function
-- instead of a finalizer pointer
foreign import capi unsafe "llvm-c/Core.h LLVMDisposeValueMetadataEntries"
    disposeValueMetadataEntries :: ValueMetadataEntriesRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMValueMetadataEntriesGetKind"
    valueMetadataEntriesGetKind :: ValueMetadataEntriesRef -> CUInt -> IO CUInt

foreign import capi unsafe "llvm-c/Core.h LLVMValueMetadataEntriesGetMetadata"
    valueMetadataEntriesGetMetadata :: ValueMetadataEntriesRef -> CUInt -> IO MetaDataRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetPoison"
    getPoison :: Raw.TypeRef -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetNamedFunctionWithLength"
    getNamedFunctionWithLength :: Raw.ModuleRef -> CStringLenAsText -> CSize -> IO (MightBeNull Raw.ValueRef)

foreign import capi unsafe "llvm-c/Core.h LLVMIsFunctionVarArg"
    isFunctionVarArg :: FunctionTypeRef -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMGetReturnType"
    getReturnType :: FunctionTypeRef -> IO Raw.TypeRef

foreign import capi unsafe "llvm-c/Core.h LLVMPrintTypeToString"
    printTypeToString :: Raw.TypeRef -> IO MessageCString

foreign import capi unsafe "llvm-c/Core.h LLVMGetNumArgOperands"
    getNumArgOperands :: Raw.ValueRef -> IO CUInt

foreign import capi unsafe "llvm-c/Core.h LLVMSetInstructionCallConv"
    setInstructionCallConv :: Raw.ValueRef -> RawCallingConvention -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetInstructionCallConv"
    getInstructionCallConv :: Raw.ValueRef -> IO RawCallingConvention

foreign import capi unsafe "llvm-c/Core.h LLVMSetInstrParamAlignment"
    setInstrParamAlignment :: Raw.ValueRef -> CUInt -> CUInt -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMAddCallSiteAttribute"
    addCallSiteAttribute :: Raw.ValueRef -> CUInt -> Raw.AttributeRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetCallSiteAttributeCount"
    getCallSiteAttributeCount :: Raw.ValueRef -> CUInt -> IO CUInt

foreign import capi unsafe "llvm-c/Core.h LLVMGetCallSiteAttributes"
    getCallSiteAttributes :: Raw.ValueRef -> CUInt -> Ptr Raw.AttributeRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetCallSiteEnumAttribute"
    getCallSiteEnumAttribute :: Raw.ValueRef -> CUInt -> CUInt -> IO Raw.AttributeRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetCallSiteStringAttribute"
    getCallSiteStringAttribute :: Raw.ValueRef -> CUInt -> CStringLenAsText -> CUInt -> IO Raw.AttributeRef

foreign import capi unsafe "llvm-c/Core.h LLVMRemoveCallSiteEnumAttribute"
    removeCallSiteEnumAttribute :: Raw.ValueRef -> CUInt -> Raw.AttributeKind -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMRemoveCallSiteStringAttribute"
    removeCallSiteStringAttribute :: Raw.ValueRef -> CUInt -> CStringLenAsText -> CUInt -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetCalledFunctionType"
    getCalledFunctionType :: Raw.ValueRef -> IO FunctionTypeRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetNumOperandBundles"
    getNumOperandBundles :: Raw.ValueRef -> IO CUInt

foreign import capi unsafe "llvm-c/Core.h LLVMGetOperandBundleAtIndex"
    getOperandBundleAtIndex :: Raw.ValueRef -> CUInt -> IO OwnedOperandBundleRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetTailCallKind"
    getTailCallKind :: Raw.ValueRef -> IO RawTailCallKind

foreign import capi unsafe "llvm-c/Core.h LLVMSetTailCallKind"
    setTailCallKind :: Raw.ValueRef -> RawTailCallKind -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetNormalDest"
    getNormalDest :: Raw.ValueRef -> IO Raw.BasicBlockRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetUnwindDest"
    getUnwindDest :: Raw.ValueRef -> IO Raw.BasicBlockRef

foreign import capi unsafe "llvm-c/Core.h LLVMSetNormalDest"
    setNormalDest :: Raw.ValueRef -> Raw.BasicBlockRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMSetUnwindDest"
    setUnwindDest :: Raw.ValueRef -> Raw.BasicBlockRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetCallBrDefaultDest"
    getCallBrDefaultDest :: Raw.ValueRef -> IO Raw.BasicBlockRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetCallBrNumIndirectDests"
    getCallBrNumIndirectDests :: Raw.ValueRef -> IO CUInt

foreign import capi unsafe "llvm-c/Core.h LLVMGetCallBrIndirectDest"
    getCallBrIndirectDest :: Raw.ValueRef -> CUInt -> IO Raw.BasicBlockRef

foreign import capi unsafe "llvm-c/Core.h LLVMSetFunctionCallConv"
    setFunctionCallConv :: Raw.ValueRef -> RawCallingConvention -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMHasPersonalityFn"
    hasPersonalityFn :: Raw.ValueRef -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMGetPersonalityFn"
    getPersonalityFn :: Raw.ValueRef -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMSetPersonalityFn"
    setPersonalityFn :: Raw.ValueRef -> Raw.ValueRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMLookupIntrinsicID"
    lookupIntrinsicID :: CStringLenAsText -> CSize -> IO CUInt

foreign import capi unsafe "llvm-c/Core.h LLVMGetIntrinsicID"
    getIntrinsicID :: Raw.ValueRef -> IO CUInt

foreign import capi unsafe "llvm-c/Core.h LLVMGetIntrinsicDeclaration"
    getIntrinsicDeclaration :: Raw.ModuleRef -> CUInt -> Ptr Raw.TypeRef -> CSize -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMIntrinsicGetType"
    intrinsicGetType :: Raw.ContextRef -> CUInt -> Ptr Raw.TypeRef -> CSize -> IO Raw.TypeRef

foreign import capi unsafe "llvm-c/Core.h LLVMIntrinsicGetName"
    intrinsicGetName :: CUInt -> Ptr CSize -> IO CString

foreign import capi unsafe "llvm-c/Core.h LLVMIntrinsicCopyOverloadedName2"
    intrinsicCopyOverloadedName2 :: Raw.ModuleRef -> CUInt -> Ptr Raw.TypeRef -> CSize -> Ptr CSize -> IO CString

foreign import capi unsafe "llvm-c/Core.h LLVMIntrinsicIsOverloaded"
    intrinsicIsOverloaded :: CUInt -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMGetFunctionCallConv"
    getFunctionCallConv :: Raw.ValueRef -> IO RawCallingConvention

foreign import capi unsafe "llvm-c/Core.h LLVMGetGC"
    getGC :: Raw.ValueRef -> IO UnownedCString

foreign import capi unsafe "llvm-c/Core.h LLVMSetGC"
    setGC :: Raw.ValueRef -> CString -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetPrefixData"
    getPrefixData :: Raw.ValueRef -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMSetPrefixData"
    setPrefixData :: Raw.ValueRef -> Raw.ValueRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMHasPrefixData"
    hasPrefixData :: Raw.ValueRef -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMGetPrologueData"
    getPrologueData :: Raw.ValueRef -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMSetPrologueData"
    setPrologueData :: Raw.ValueRef -> Raw.ValueRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMHasPrologueData"
    hasPrologueData :: Raw.ValueRef -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h LLVMAddAttributeAtIndex"
    addAttributeAtIndex :: Raw.ValueRef -> CUInt -> Raw.AttributeRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetAttributeCountAtIndex"
    getAttributeCountAtIndex :: Raw.ValueRef -> CUInt -> IO CUInt

foreign import capi unsafe "llvm-c/Core.h LLVMGetAttributesAtIndex"
    getAttributesAtIndex :: Raw.ValueRef -> CUInt -> Ptr Raw.AttributeRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetEnumAttributeAtIndex"
    getEnumAttributeAtIndex :: Raw.ValueRef -> CUInt -> Raw.AttributeKind -> IO Raw.AttributeRef

foreign import capi unsafe "llvm-c/Core.h LLVMGetStringAttributeAtIndex"
    getStringAttributeAtIndex :: Raw.ValueRef -> CUInt -> CStringLenAsText -> CUInt -> IO Raw.AttributeRef

foreign import capi unsafe "llvm-c/Core.h LLVMRemoveEnumAttributeAtIndex"
    removeEnumAttributeAtIndex :: Raw.ValueRef -> CUInt -> Raw.AttributeKind -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMRemoveStringAttributeAtIndex"
    removeStringAttributeAtIndex :: Raw.ValueRef -> CUInt -> CStringLenAsText -> CUInt -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMAddTargetDependentFunctionAttr"
    addTargetDependentFunctionAttr :: Raw.ValueRef -> CString -> CString -> IO ()

foreign import capi unsafe "llvm-c/Target.h LLVMInitializeAllTargetInfos"
    initializeAllTargetInfos :: IO ()

foreign import capi unsafe "llvm-c/Target.h LLVMInitializeAllTargets"
    initializeAllTargets :: IO ()

foreign import capi unsafe "llvm-c/Target.h LLVMInitializeAllTargetMCs"
    initializeAllTargetMCs :: IO ()

foreign import capi unsafe "llvm-c/Target.h LLVMInitializeAllAsmPrinters"
    initializeAllAsmPrinters :: IO ()

foreign import capi unsafe "llvm-c/Target.h LLVMInitializeAllAsmParsers"
    initializeAllAsmParsers :: IO ()

foreign import capi unsafe "llvm-c/Target.h LLVMInitializeAllDisassemblers"
    initializeAllDisassemblers :: IO ()

foreign import capi unsafe "llvm-c/Target.h LLVMInitializeNativeTarget"
    initializeNativeTarget :: IO Raw.Bool

foreign import capi unsafe "llvm-c/Target.h LLVMInitializeNativeAsmParser"
    initializeNativeAsmParser :: IO Raw.Bool

foreign import capi unsafe "llvm-c/Target.h LLVMInitializeNativeAsmPrinter"
    initializeNativeAsmPrinter :: IO Raw.Bool

foreign import capi unsafe "llvm-c/Target.h LLVMInitializeNativeDisassembler"
    initializeNativeDisassembler :: IO Raw.Bool

foreign import capi unsafe "llvm-c/Target.h LLVMGetModuleDataLayout"
    getModuleDataLayout :: Raw.ModuleRef -> IO TargetDataRef

foreign import capi unsafe "llvm-c/Target.h LLVMSetModuleDataLayout"
    setModuleDataLayout :: Raw.ModuleRef -> TargetDataRef -> IO ()

foreign import capi unsafe "llvm-c/Target.h LLVMCreateTargetData"
    createTargetData :: CString -> IO TargetDataRef

foreign import capi unsafe "llvm-c/Target.h &LLVMDisposeTargetData"
    disposeTargetData :: FinalizerPtr OpaqueTargetData

foreign import capi unsafe "llvm-c/Target.h LLVMAddTargetLibraryInfo"
    addTargetLibraryInfo :: Raw.TargetLibraryInfoRef -> Raw.PassManagerRef -> IO ()

foreign import capi unsafe "llvm-c/Target.h LLVMCopyStringRepOfTargetData"
    copyStringRepOfTargetData :: TargetDataRef -> IO MessageCString

foreign import capi unsafe "llvm-c/Target.h LLVMByteOrder"
    byteOrder :: TargetDataRef -> IO RawByteOrdering

foreign import capi unsafe "llvm-c/Target.h LLVMPointerSize"
    pointerSize :: TargetDataRef -> IO CUInt

foreign import capi unsafe "llvm-c/Target.h LLVMPointerSizeForAS"
    pointerSizeForAS :: TargetDataRef -> CUInt -> IO CUInt

foreign import capi unsafe "llvm-c/Target.h LLVMIntPtrTypeInContext"
    intPtrTypeInContext :: Raw.ContextRef -> TargetDataRef -> IO Raw.TypeRef

foreign import capi unsafe "llvm-c/Target.h LLVMIntPtrTypeForASInContext"
    intPtrTypeForASInContext :: Raw.ContextRef -> TargetDataRef -> CUInt -> IO Raw.TypeRef

foreign import capi unsafe "llvm-c/Target.h LLVMSizeOfTypeInBits"
    sizeOfTypeInBits :: TargetDataRef -> Raw.TypeRef -> IO Word64

foreign import capi unsafe "llvm-c/Target.h LLVMStoreSizeOfType"
    storeSizeOfType :: TargetDataRef -> Raw.TypeRef -> IO Word64

foreign import capi unsafe "llvm-c/Target.h LLVMABISizeOfType"
    abiSizeOfType :: TargetDataRef -> Raw.TypeRef -> IO Word64

foreign import capi unsafe "llvm-c/Target.h LLVMABIAlignmentOfType"
    abiAlignmentOfType :: TargetDataRef -> Raw.TypeRef -> IO CUInt

foreign import capi unsafe "llvm-c/Target.h LLVMCallFrameAlignmentOfType"
    callFrameAlignmentOfType :: TargetDataRef -> Raw.TypeRef -> IO CUInt

foreign import capi unsafe "llvm-c/Target.h LLVMPreferredAlignmentOfType"
    preferredAlignmentOfType :: TargetDataRef -> Raw.TypeRef -> IO CUInt

foreign import capi unsafe "llvm-c/Target.h LLVMPreferredAlignmentOfGlobal"
    preferredAlignmentOfGlobal :: TargetDataRef -> GlobalRef -> IO CUInt

foreign import capi unsafe "llvm-c/Target.h LLVMElementAtOffset"
    elementAtOffset :: TargetDataRef -> Raw.TypeRef -> Word64 -> IO CUInt

foreign import capi unsafe "llvm-c/Target.h LLVMOffsetOfElement"
    llvmOffsetOfElement :: TargetDataRef -> Raw.TypeRef -> CUInt -> IO Word64

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMGetFirstTarget"
    getFirstTarget :: IO (MightBeNull TargetRef)

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMGetNextTarget"
    getNextTarget :: TargetRef -> IO (MightBeNull TargetRef)

foreign import capi unsafe "llvm-c/Target.h LLVMGetTargetFromName"
    getTargetFromName :: CString -> IO (MightBeNull TargetRef)

foreign import capi unsafe "llvm-c/Target.h LLVMGetTargetFromTriple"
    getTargetFromTriple :: CString -> Ptr TargetRef -> Ptr CString -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Target.h LLVMGetTargetName"
    getTargetName :: TargetRef -> IO UnownedCString

foreign import capi unsafe "llvm-c/Target.h LLVMGetTargetDescription"
    getTargetDescription :: TargetRef -> IO UnownedCString

foreign import capi unsafe "llvm-c/Target.h LLVMTargetHasJIT"
    targetHasJIT :: TargetRef -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Target.h LLVMTargetHasTargetMachine"
    targetHasTargetMachine :: TargetRef -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Target.h LLVMTargetHasAsmBackend"
    targetHasAsmBackend :: TargetRef -> IO Raw.Bool

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMCreateTargetMachineOptions"
    createTargetMachineOptions :: IO TargetMachineOptionsRef

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMDisposeTargetMachineOptions"
    disposeTargetMachineOptions :: TargetMachineOptionsRef -> IO ()

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMTargetMachineOptionsSetCPU"
    targetMachineOptionsSetCPU :: TargetMachineOptionsRef -> CString -> IO ()

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMTargetMachineOptionsSetFeatures"
    targetMachineOptionsSetFeatures :: TargetMachineOptionsRef -> CString -> IO ()

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMTargetMachineOptionsSetABI"
    targetMachineOptionsSetABI :: TargetMachineOptionsRef -> CString -> IO ()

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMTargetMachineOptionsSetCodeGenOptLevel"
    targetMachineOptionsSetCodeGenOptLevel :: TargetMachineOptionsRef -> RawCodeGenOptLevel -> IO ()

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMTargetMachineOptionsSetRelocMode"
    targetMachineOptionsSetRelocMode :: TargetMachineOptionsRef -> RawRelocMode -> IO ()

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMTargetMachineOptionsSetCodeModel"
    targetMachineOptionsSetCodeModel :: TargetMachineOptionsRef -> RawCodeModel -> IO ()

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMTargetMachineOptionsSetCodeGenOptLevel"
    targetMachineSetCodeGenOptLevel :: TargetMachineOptionsRef -> RawCodeGenOptLevel -> IO ()

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMTargetMachineOptionsSetRelocMode"
    targetMachineSetRelocMode :: TargetMachineOptionsRef -> RawRelocMode -> IO ()

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMTargetMachineOptionsSetCodeModel"
    targetMachineSetCodeModel :: TargetMachineOptionsRef -> RawCodeModel -> IO ()

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMCreateTargetMachineWithOptions"
    createTargetMachineWithOptions ::
        TargetRef ->
        CString ->
        TargetMachineOptionsRef ->
        IO (MightBeNull (AsForeignPtrWith "disposeTargetMachine" TargetMachineRef))

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMCreateTargetMachine"
    createTargetMachine ::
        TargetRef ->
        CString ->
        CString ->
        CString ->
        RawCodeGenOptLevel ->
        RawRelocMode ->
        RawCodeModel ->
        IO (MightBeNull (AsForeignPtrWith "disposeTargetMachine" TargetMachineRef))

foreign import capi unsafe "llvm-c/TargetMachine.h &LLVMDisposeTargetMachine"
    disposeTargetMachine :: FinalizerPtr OpaqueTargetMachine

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMGetTargetMachineTarget"
    getTargetMachineTarget :: TargetMachineRef -> IO TargetRef

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMGetTargetMachineTriple"
    getTargetMachineTriple :: TargetMachineRef -> IO MessageCString

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMGetTargetMachineCPU"
    getTargetMachineCPU :: TargetMachineRef -> IO MessageCString

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMGetTargetMachineFeatureString"
    getTargetMachineFeatureString :: TargetMachineRef -> IO MessageCString

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMCreateTargetDataLayout"
    createTargetDataLayout :: TargetMachineRef -> IO (AsForeignPtrWith "disposeTargetData" TargetDataRef)

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMSetTargetMachineAsmVerbosity"
    setTargetMachineAsmVerbosity :: TargetMachineRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMSetTargetMachineFastISel"
    setTargetMachineFastISel :: TargetMachineRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMSetTargetMachineGlobalISel"
    setTargetMachineGlobalISel :: TargetMachineRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMSetTargetMachineGlobalISelAbort"
    setTargetMachineGlobalISelAbort :: TargetMachineRef -> RawGlobalISELAbortMode -> IO ()

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMSetTargetMachineMachineOutliner"
    setTargetMachineMachineOutliner :: TargetMachineRef -> Raw.Bool -> IO ()

foreign import capi safe "llvm-c/TargetMachine.h LLVMTargetMachineEmitToFile"
    targetMachineEmitToFile ::
        TargetMachineRef ->
        Raw.ModuleRef ->
        CStringAsOSPath ->
        RawCodeGenFileType ->
        Ptr CString ->
        IO Raw.Bool

foreign import capi safe "llvm-c/TargetMachine.h LLVMTargetMachineEmitToMemoryBuffer"
    targetMachineEmitToMemoryBuffer ::
        TargetMachineRef ->
        Raw.ModuleRef ->
        RawCodeGenFileType ->
        Ptr CString ->
        MemoryBufferRef ->
        IO Raw.Bool

foreign import capi unsafe "llvm-c/Core.h &LLVMDisposeMemoryBuffer"
    disposeMemoryBuffer :: FinalizerPtr OpaqueMemoryBuffer

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMGetDefaultTargetTriple"
    getDefaultTargetTriple :: IO MessageCString

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMNormalizeTargetTriple"
    normalizeTargetTriple :: CString -> IO MessageCString

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMGetHostCPUName"
    getHostCPUName :: IO MessageCString

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMGetHostCPUFeatures"
    getHostCPUFeatures :: IO MessageCString

foreign import capi unsafe "llvm-c/TargetMachine.h LLVMAddAnalysisPasses"
    addAnalysisPasses :: TargetMachineRef -> Raw.PassManagerRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMSetTarget"
    setTarget :: Raw.ModuleRef -> CString -> IO ()

foreign import capi unsafe "llvm-c/Analysis.h LLVMVerifyModule"
    verifyModule :: Raw.ModuleRef -> RawVerifierFailureAction -> Ptr CString -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Analysis.h LLVMVerifyFunction"
    verifyFunction :: Raw.ValueRef -> RawVerifierFailureAction -> IO Raw.Bool

foreign import capi unsafe "llvm-c/Analysis.h LLVMViewFunctionCFG"
    viewFunctionCFG :: Raw.ValueRef -> IO ()

foreign import capi unsafe "llvm-c/Analysis.h LLVMViewFunctionCFGOnly"
    viewFunctionCFGOnly :: Raw.ValueRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMTypeOf"
    typeOf :: Raw.ValueRef -> IO Raw.TypeRef

foreign import capi unsafe "llvm-c/Core.h LLVMPrintValueToString"
    printValueToString :: Raw.ValueRef -> IO MessageCString

foreign import capi unsafe "llvm-c/Core.h &LLVMDisposeModule"
    disposeModule :: FinalizerPtr Raw.Module

foreign import capi unsafe "llvm-c/Core.h &LLVMContextDispose"
    contextDispose :: FinalizerPtr Raw.Context

foreign import capi unsafe "llvm-c/Core.h &LLVMDisposeBuilder"
    disposeBuilder :: FinalizerPtr Raw.Builder

foreign import capi unsafe "llvm-c/Core.h LLVMAddFunction"
    addFunction :: Raw.ModuleRef -> CString -> FunctionTypeRef -> IO Raw.ValueRef

foreign import capi unsafe "llvm-c/Core.h LLVMArrayType2"
    arrayType2 :: Raw.TypeRef -> Word64 -> IO Raw.TypeRef

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMRunPasses"
    runPasses :: Raw.ModuleRef -> CString -> TargetMachineRef -> PassBuilderOptionsRef -> IO ErrorRef

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMRunPassesOnFunction"
    runPassesOnFunction :: Raw.ValueRef -> CString -> TargetMachineRef -> PassBuilderOptionsRef -> IO ErrorRef

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMCreatePassBuilderOptions"
    createPassBuilderOptions :: IO PassBuilderOptionsRef

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMPassBuilderOptionsSetVerifyEach"
    passBuilderOptionsSetVerifyEach :: PassBuilderOptionsRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMPassBuilderOptionsSetDebugLogging"
    passBuilderOptionsSetDebugLogging :: PassBuilderOptionsRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMPassBuilderOptionsSetAAPipeline"
    passBuilderOptionsSetAAPipeline :: PassBuilderOptionsRef -> CString -> IO ()

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMPassBuilderOptionsSetLoopInterleaving"
    passBuilderOptionsSetLoopInterleaving :: PassBuilderOptionsRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMPassBuilderOptionsSetLoopVectorization"
    passBuilderOptionsSetLoopVectorization :: PassBuilderOptionsRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMPassBuilderOptionsSetSLPVectorization"
    passBuilderOptionsSetSLPVectorization :: PassBuilderOptionsRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMPassBuilderOptionsSetLoopUnrolling"
    passBuilderOptionsSetLoopUnrolling :: PassBuilderOptionsRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMPassBuilderOptionsSetForgetAllSCEVInLoopUnroll"
    passBuilderOptionsSetForgetAllSCEVInLoopUnroll :: PassBuilderOptionsRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMPassBuilderOptionsSetLicmMssaOptCap"
    passBuilderOptionsSetLicmMssaOptCap :: PassBuilderOptionsRef -> CUInt -> IO ()

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMPassBuilderOptionsSetLicmMssaNoAccForPromotionCap"
    passBuilderOptionsSetLicmMssaNoAccForPromotionCap :: PassBuilderOptionsRef -> CUInt -> IO ()

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMPassBuilderOptionsSetCallGraphProfile"
    passBuilderOptionsSetCallGraphProfile :: PassBuilderOptionsRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMPassBuilderOptionsSetMergeFunctions"
    passBuilderOptionsSetMergeFunctions :: PassBuilderOptionsRef -> Raw.Bool -> IO ()

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMPassBuilderOptionsSetInlinerThreshold"
    passBuilderOptionsSetInlinerThreshold :: PassBuilderOptionsRef -> CInt -> IO ()

foreign import capi unsafe "llvm-c/Transforms/PassBuilder.h LLVMDisposePassBuilderOptions"
    disposePassBuilderOptions :: PassBuilderOptionsRef -> IO ()

foreign import capi unsafe "llvm-c/Error.h LLVMGetErrorMessage"
    getErrorMessage :: ErrorRef -> IO MessageCString

foreign import capi unsafe "llvm-c/Core.h LLVMCreateOperandBundle"
    createOperandBundle :: CString -> CSize -> Ptr Raw.ValueRef -> CUInt -> IO OperandBundleRef

foreign import capi unsafe "llvm-c/Core.h LLVMDisposeOperandBundle"
    disposeOperandBundle :: OperandBundleRef -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetVersion"
    getVersion :: Ptr CUInt -> Ptr CUInt -> Ptr CUInt -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMSetValueName2"
    setValueName2 :: Raw.ValueRef -> CStringLenAsText -> CSize -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetValueName2"
    getValueName2 :: Raw.ValueRef -> Ptr CSize -> IO CString

foreign import capi unsafe "llvm-c/Core.h LLVMSetOrdering"
    setOrdering :: Raw.ValueRef -> RawAtomicOrdering -> IO ()

foreign import capi unsafe "llvm-c/Core.h LLVMGetOrdering"
    getOrdering :: Raw.ValueRef -> IO RawAtomicOrdering
