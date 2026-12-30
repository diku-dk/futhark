{-# OPTIONS_GHC -fomit-interface-pragmas #-}

-- | All (almost) compiler pipelines end with an t'Action', which does
-- something with the result of the pipeline.
module Futhark.Actions
  ( printAction,
    printAliasesAction,
    printLastUseGPU,
    printFusionGraph,
    printInterferenceGPU,
    printMemAliasGPU,
    printMemoryAccessAnalysis,
    callGraphAction,
    impCodeGenAction,
    kernelImpCodeGenAction,
    multicoreImpCodeGenAction,
    webgpuImpCodeGenAction,
    metricsAction,
    compileCAction,
    compileCtoWASMAction,
    compileOpenCLAction,
    compileCUDAAction,
    compileHIPAction,
    compileMetalAction,
    compileMulticoreAction,
    compileMulticoreToISPCAction,
    compileMulticoreToWASMAction,
    compilePythonAction,
    compilePyOpenCLAction,
    compileWebGPUAction,
    runSOACSAction,
    runGPUAction,
  )
where

import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.State (get)
import Data.Aeson qualified as JSON
import Data.Bifunctor
import Data.ByteString.Lazy.Char8 qualified as BS
import Data.List (intercalate)
import Data.Map qualified as M
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.IO qualified as T
import Futhark.Analysis.AccessPattern
import Futhark.Analysis.Alias
import Futhark.Analysis.CallGraph (buildCallGraph)
import Futhark.Analysis.Interference qualified as Interference
import Futhark.Analysis.LastUse qualified as LastUse
import Futhark.Analysis.MemAlias qualified as MemAlias
import Futhark.Analysis.Metrics
import Futhark.CodeGen.Backends.CCUDA qualified as CCUDA
import Futhark.CodeGen.Backends.COpenCL qualified as COpenCL
import Futhark.CodeGen.Backends.CWebGPU qualified as CWebGPU
import Futhark.CodeGen.Backends.GenericC qualified as GC
import Futhark.CodeGen.Backends.GenericWASM qualified as GenericWASM
import Futhark.CodeGen.Backends.HIP qualified as HIP
import Futhark.CodeGen.Backends.Metal qualified as Metal
import Futhark.CodeGen.Backends.MulticoreC qualified as MulticoreC
import Futhark.CodeGen.Backends.MulticoreISPC qualified as MulticoreISPC
import Futhark.CodeGen.Backends.MulticoreWASM qualified as MulticoreWASM
import Futhark.CodeGen.Backends.PyOpenCL qualified as PyOpenCL
import Futhark.CodeGen.Backends.SequentialC qualified as SequentialC
import Futhark.CodeGen.Backends.SequentialPython qualified as SequentialPy
import Futhark.CodeGen.Backends.SequentialWASM qualified as SequentialWASM
import Futhark.CodeGen.ImpGen.GPU qualified as ImpGenGPU
import Futhark.CodeGen.ImpGen.Multicore qualified as ImpGenMulticore
import Futhark.CodeGen.ImpGen.Sequential qualified as ImpGenSequential
import Futhark.CodeGen.ImpGen.WebGPU qualified as ImpGenWebGPU
import Futhark.Compiler.CLI
import Futhark.Data qualified as V
import Futhark.Data.Reader (readValues)
import Futhark.IR
import Futhark.IR.GPU (GPU)
import Futhark.IR.GPUMem (GPUMem)
import Futhark.IR.MCMem (MCMem)
import Futhark.IR.Run (runGPU, runSOACS)
import Futhark.IR.SOACS (SOACS)
import Futhark.IR.SeqMem (SeqMem)
import Futhark.Optimise.Fusion.GraphRep qualified
import Futhark.Util (runProgramWithExitCode, unixEnvironment)
import Futhark.Util.Pretty (Doc, pretty, putDocLn, (</>))
import Futhark.Version (versionString)
import System.Directory
import System.Exit
import System.FilePath hiding ((</>))
import System.IO
import System.Info qualified

-- | Convert the program and compiler state to a textual form.
progDoc :: (PrettyRep rep) => Prog rep -> FutharkM (Doc a)
progDoc prog = do
  state <- get
  pure $ pretty state </> mempty </> pretty prog

-- | Print the result to stdout.
printAction :: (ASTRep rep) => Action rep
printAction =
  Action
    { actionName = "Prettyprint",
      actionDescription = "Prettyprint the resulting internal representation on standard output.",
      actionProcedure = liftIO . putDocLn <=< progDoc
    }

-- | Print the result to stdout, alias annotations.
printAliasesAction :: (AliasableRep rep) => Action rep
printAliasesAction =
  Action
    { actionName = "Prettyprint",
      actionDescription = "Prettyprint the resulting internal representation on standard output.",
      actionProcedure = liftIO . putDocLn . pretty . aliasAnalysis
    }

-- | Print last use information to stdout.
printLastUseGPU :: Action GPUMem
printLastUseGPU =
  Action
    { actionName = "print last use gpu",
      actionDescription = "Print last use information on gpu.",
      actionProcedure =
        liftIO
          . putStrLn
          . prettyString
          . bimap M.toList (M.toList . fmap M.toList)
          . LastUse.lastUseGPUMem
          . aliasAnalysis
    }

-- | Print fusion graph to stdout.
printFusionGraph :: Action SOACS
printFusionGraph =
  Action
    { actionName = "print fusion graph",
      actionDescription = "Print fusion graph in Graphviz format.",
      actionProcedure =
        liftIO
          . mapM_
            ( putStrLn
                . Futhark.Optimise.Fusion.GraphRep.pprg
                . Futhark.Optimise.Fusion.GraphRep.mkDepGraphForFun
            )
          . progFuns
    }

-- | Print interference information to stdout.
printInterferenceGPU :: Action GPUMem
printInterferenceGPU =
  Action
    { actionName = "print interference gpu",
      actionDescription = "Print interference information on gpu.",
      actionProcedure = liftIO . print . Interference.analyseProgGPU
    }

-- | Print memory alias information to stdout
printMemAliasGPU :: Action GPUMem
printMemAliasGPU =
  Action
    { actionName = "print mem alias gpu",
      actionDescription = "Print memory alias information on gpu.",
      actionProcedure = liftIO . print . MemAlias.analyzeGPUMem
    }

-- | Print result of array access analysis on the IR
printMemoryAccessAnalysis :: (Analyse rep) => Action rep
printMemoryAccessAnalysis =
  Action
    { actionName = "array-access-analysis",
      actionDescription = "Prettyprint the array access analysis to standard output.",
      actionProcedure = liftIO . putStrLn . prettyString . analyseDimAccesses
    }

-- | Print call graph to stdout.
callGraphAction :: Action SOACS
callGraphAction =
  Action
    { actionName = "call-graph",
      actionDescription = "Prettyprint the callgraph of the result to standard output.",
      actionProcedure = liftIO . putStrLn . prettyString . buildCallGraph
    }

-- | Print metrics about AST node counts to stdout.
metricsAction :: (OpMetrics (Op rep)) => Action rep
metricsAction =
  Action
    { actionName = "Compute metrics",
      actionDescription = "Print metrics on the final AST.",
      actionProcedure = liftIO . putStr . show . progMetrics
    }

-- | Convert the program to sequential ImpCode and print it to stdout.
impCodeGenAction :: Action SeqMem
impCodeGenAction =
  Action
    { actionName = "Compile imperative",
      actionDescription = "Translate program into imperative IL and write it on standard output.",
      actionProcedure = liftIO . putStrLn . prettyString . snd <=< ImpGenSequential.compileProg
    }

-- | Convert the program to GPU ImpCode and print it to stdout.
kernelImpCodeGenAction :: Action GPUMem
kernelImpCodeGenAction =
  Action
    { actionName = "Compile imperative kernels",
      actionDescription = "Translate program into imperative IL with kernels and write it on standard output.",
      actionProcedure = liftIO . putStrLn . prettyString . snd <=< ImpGenGPU.compileProgHIP
    }

-- | Convert the program to CPU multicore ImpCode and print it to stdout.
multicoreImpCodeGenAction :: Action MCMem
multicoreImpCodeGenAction =
  Action
    { actionName = "Compile to imperative multicore",
      actionDescription = "Translate program into imperative multicore IL and write it on standard output.",
      actionProcedure = liftIO . putStrLn . prettyString . snd <=< ImpGenMulticore.compileProg
    }

-- | Convert the program to WebGPU ImpCode and print it to stdout.
webgpuImpCodeGenAction :: Action GPUMem
webgpuImpCodeGenAction =
  Action
    { actionName = "Compile imperative WebGPU",
      actionDescription = "Translate program into imperative IL with WebGPU and write it on standard output.",
      actionProcedure = liftIO . putStrLn . prettyString . snd <=< ImpGenWebGPU.compileProg
    }

-- Lines that we prepend (in comments) to generated code.
headerLines :: [T.Text]
headerLines = T.lines $ "Generated by Futhark " <> versionString

cHeaderLines :: [T.Text]
cHeaderLines = map ("// " <>) headerLines

pyHeaderLines :: [T.Text]
pyHeaderLines = map ("# " <>) headerLines

cPrependHeader :: T.Text -> T.Text
cPrependHeader = (T.unlines cHeaderLines <>)

pyPrependHeader :: T.Text -> T.Text
pyPrependHeader = (T.unlines pyHeaderLines <>)

cmdCC :: String
cmdCC = fromMaybe "cc" $ lookup "CC" unixEnvironment

cmdCFLAGS :: [String] -> [String]
cmdCFLAGS def = maybe def words $ lookup "CFLAGS" unixEnvironment

cmdISPCFLAGS :: [String] -> [String]
cmdISPCFLAGS def = maybe def words $ lookup "ISPCFLAGS" unixEnvironment

runCC :: String -> String -> [String] -> [String] -> FutharkM ()
runCC cpath outpath cflags_def ldflags = do
  ret <-
    liftIO $
      runProgramWithExitCode
        cmdCC
        ( [cpath, "-o", outpath]
            ++ cmdCFLAGS cflags_def
            ++
            -- The default LDFLAGS are always added.
            ldflags
        )
        mempty
  case ret of
    Left err ->
      externalErrorS $ "Failed to run " ++ cmdCC ++ ": " ++ show err
    Right (ExitFailure code, _, gccerr) ->
      externalErrorS $
        cmdCC
          ++ " failed with code "
          ++ show code
          ++ ":\n"
          ++ gccerr
    Right (ExitSuccess, _, _) ->
      pure ()

runISPC :: String -> String -> String -> String -> [String] -> [String] -> [String] -> FutharkM ()
runISPC ispcpath outpath cpath ispcextension ispc_flags cflags_def ldflags = do
  ret_ispc <-
    liftIO $
      runProgramWithExitCode
        cmdISPC
        ( [ispcpath, "-o", ispcbase `addExtension` "o"]
            ++ ["--addressing=64", "--pic"]
            ++ cmdISPCFLAGS ispc_flags -- These flags are always needed
        )
        mempty
  ret <-
    liftIO $
      runProgramWithExitCode
        cmdCC
        ( [ispcbase `addExtension` "o"]
            ++ [cpath, "-o", outpath]
            ++ cmdCFLAGS cflags_def
            ++
            -- The default LDFLAGS are always added.
            ldflags
        )
        mempty
  case ret_ispc of
    Left err ->
      externalErrorS $ "Failed to run " ++ cmdISPC ++ ": " ++ show err
    Right (ExitFailure code, _, ispcerr) -> throwError cmdISPC code ispcerr
    Right (ExitSuccess, _, _) ->
      case ret of
        Left err ->
          externalErrorS $ "Failed to run ispc: " ++ show err
        Right (ExitFailure code, _, gccerr) -> throwError cmdCC code gccerr
        Right (ExitSuccess, _, _) ->
          pure ()
  where
    cmdISPC = "ispc"
    ispcbase = outpath <> ispcextension
    throwError prog code err =
      externalErrorS $
        prog
          ++ " failed with code "
          ++ show code
          ++ ":\n"
          ++ err

-- | The @futhark c@ action.
compileCAction :: FutharkConfig -> CompilerMode -> FilePath -> Action SeqMem
compileCAction fcfg mode outpath =
  Action
    { actionName = "Compile to sequential C",
      actionDescription = "Compile to sequential C",
      actionProcedure = helper
    }
  where
    helper prog = do
      cprog <- handleWarnings fcfg $ SequentialC.compileProg versionString prog
      let cpath = outpath `addExtension` "c"
          hpath = outpath `addExtension` "h"
          jsonpath = outpath `addExtension` "json"

      case mode of
        ToLibrary -> do
          let (header, impl, manifest) = SequentialC.asLibrary cprog
          liftIO $ T.writeFile hpath $ cPrependHeader header
          liftIO $ T.writeFile cpath $ cPrependHeader impl
          liftIO $ T.writeFile jsonpath manifest
        ToExecutable -> do
          liftIO $ T.writeFile cpath $ SequentialC.asExecutable cprog
          runCC cpath outpath ["-O3", "-std=c99"] ["-lm"]
        ToServer -> do
          liftIO $ T.writeFile cpath $ SequentialC.asServer cprog
          runCC cpath outpath ["-O3", "-std=c99"] ["-lm"]

-- | The @futhark opencl@ action.
compileOpenCLAction :: FutharkConfig -> CompilerMode -> FilePath -> Action GPUMem
compileOpenCLAction fcfg mode outpath =
  Action
    { actionName = "Compile to OpenCL",
      actionDescription = "Compile to OpenCL",
      actionProcedure = helper
    }
  where
    helper prog = do
      cprog <- handleWarnings fcfg $ COpenCL.compileProg versionString prog
      let cpath = outpath `addExtension` "c"
          hpath = outpath `addExtension` "h"
          jsonpath = outpath `addExtension` "json"
          extra_options
            | System.Info.os == "darwin" =
                ["-framework", "OpenCL"]
            | System.Info.os == "mingw32" =
                ["-lOpenCL64"]
            | otherwise =
                ["-lOpenCL"]

      case mode of
        ToLibrary -> do
          let (header, impl, manifest) = COpenCL.asLibrary cprog
          liftIO $ T.writeFile hpath $ cPrependHeader header
          liftIO $ T.writeFile cpath $ cPrependHeader impl
          liftIO $ T.writeFile jsonpath manifest
        ToExecutable -> do
          liftIO $ T.writeFile cpath $ cPrependHeader $ COpenCL.asExecutable cprog
          runCC cpath outpath ["-O", "-std=c99"] ("-lm" : extra_options)
        ToServer -> do
          liftIO $ T.writeFile cpath $ cPrependHeader $ COpenCL.asServer cprog
          runCC cpath outpath ["-O", "-std=c99"] ("-lm" : extra_options)

-- | The @futhark cuda@ action.
compileCUDAAction :: FutharkConfig -> CompilerMode -> FilePath -> Action GPUMem
compileCUDAAction fcfg mode outpath =
  Action
    { actionName = "Compile to CUDA",
      actionDescription = "Compile to CUDA",
      actionProcedure = helper
    }
  where
    helper prog = do
      cprog <- handleWarnings fcfg $ CCUDA.compileProg versionString prog
      let cpath = outpath `addExtension` "c"
          hpath = outpath `addExtension` "h"
          jsonpath = outpath `addExtension` "json"
          extra_options =
            [ "-lcuda",
              "-lcudart",
              "-lnvrtc"
            ]
      case mode of
        ToLibrary -> do
          let (header, impl, manifest) = CCUDA.asLibrary cprog
          liftIO $ T.writeFile hpath $ cPrependHeader header
          liftIO $ T.writeFile cpath $ cPrependHeader impl
          liftIO $ T.writeFile jsonpath manifest
        ToExecutable -> do
          liftIO $ T.writeFile cpath $ cPrependHeader $ CCUDA.asExecutable cprog
          runCC cpath outpath ["-O", "-std=c99"] ("-lm" : extra_options)
        ToServer -> do
          liftIO $ T.writeFile cpath $ cPrependHeader $ CCUDA.asServer cprog
          runCC cpath outpath ["-O", "-std=c99"] ("-lm" : extra_options)

-- | The @futhark hip@ action.
compileHIPAction :: FutharkConfig -> CompilerMode -> FilePath -> Action GPUMem
compileHIPAction fcfg mode outpath =
  Action
    { actionName = "Compile to HIP",
      actionDescription = "Compile to HIP",
      actionProcedure = helper
    }
  where
    helper prog = do
      cprog <- handleWarnings fcfg $ HIP.compileProg versionString prog
      let cpath = outpath `addExtension` "c"
          hpath = outpath `addExtension` "h"
          jsonpath = outpath `addExtension` "json"
          extra_options =
            [ "-lamdhip64",
              "-lhiprtc"
            ]
      case mode of
        ToLibrary -> do
          let (header, impl, manifest) = HIP.asLibrary cprog
          liftIO $ T.writeFile hpath $ cPrependHeader header
          liftIO $ T.writeFile cpath $ cPrependHeader impl
          liftIO $ T.writeFile jsonpath manifest
        ToExecutable -> do
          liftIO $ T.writeFile cpath $ cPrependHeader $ HIP.asExecutable cprog
          runCC cpath outpath ["-O", "-std=c99"] ("-lm" : extra_options)
        ToServer -> do
          liftIO $ T.writeFile cpath $ cPrependHeader $ HIP.asServer cprog
          runCC cpath outpath ["-O", "-std=c99"] ("-lm" : extra_options)

-- | The @futhark metal@ action.
compileMetalAction :: FutharkConfig -> CompilerMode -> FilePath -> Action GPUMem
compileMetalAction fcfg mode outpath =
  Action
    { actionName = "Compile to Metal",
      actionDescription = "Compile to Metal",
      actionProcedure = helper
    }
  where
    helper prog = do
      cprog <- handleWarnings fcfg $ Metal.compileProg versionString prog
      let cpath = outpath `addExtension` "c"
          hpath = outpath `addExtension` "h"
          jsonpath = outpath `addExtension` "json"
          -- The runtime system is written in Objective-C without
          -- ARC.  These options are not part of CFLAGS, as they are
          -- always necessary.
          extra_options =
            [ "-ObjC",
              "-fno-objc-arc",
              "-framework",
              "Metal",
              "-framework",
              "Foundation"
            ]
      case mode of
        ToLibrary -> do
          let (header, impl, manifest) = Metal.asLibrary cprog
          liftIO $ T.writeFile hpath $ cPrependHeader header
          liftIO $ T.writeFile cpath $ cPrependHeader impl
          liftIO $ T.writeFile jsonpath manifest
        ToExecutable -> do
          liftIO $ T.writeFile cpath $ cPrependHeader $ Metal.asExecutable cprog
          runCC cpath outpath ["-O", "-std=c99"] ("-lm" : extra_options)
        ToServer -> do
          liftIO $ T.writeFile cpath $ cPrependHeader $ Metal.asServer cprog
          runCC cpath outpath ["-O", "-std=c99"] ("-lm" : extra_options)

-- | The @futhark multicore@ action.
compileMulticoreAction :: FutharkConfig -> CompilerMode -> FilePath -> Action MCMem
compileMulticoreAction fcfg mode outpath =
  Action
    { actionName = "Compile to multicore",
      actionDescription = "Compile to multicore",
      actionProcedure = helper
    }
  where
    helper prog = do
      cprog <- handleWarnings fcfg $ MulticoreC.compileProg versionString prog
      let cpath = outpath `addExtension` "c"
          hpath = outpath `addExtension` "h"
          jsonpath = outpath `addExtension` "json"

      case mode of
        ToLibrary -> do
          let (header, impl, manifest) = MulticoreC.asLibrary cprog
          liftIO $ T.writeFile hpath $ cPrependHeader header
          liftIO $ T.writeFile cpath $ cPrependHeader impl
          liftIO $ T.writeFile jsonpath manifest
        ToExecutable -> do
          liftIO $ T.writeFile cpath $ cPrependHeader $ MulticoreC.asExecutable cprog
          runCC cpath outpath ["-O3", "-std=c99"] ["-lm", "-pthread"]
        ToServer -> do
          liftIO $ T.writeFile cpath $ cPrependHeader $ MulticoreC.asServer cprog
          runCC cpath outpath ["-O3", "-std=c99"] ["-lm", "-pthread"]

-- | The @futhark ispc@ action.
compileMulticoreToISPCAction :: FutharkConfig -> CompilerMode -> FilePath -> Action MCMem
compileMulticoreToISPCAction fcfg mode outpath =
  Action
    { actionName = "Compile to multicore ISPC",
      actionDescription = "Compile to multicore ISPC",
      actionProcedure = helper
    }
  where
    helper prog = do
      let cpath = outpath `addExtension` "c"
          hpath = outpath `addExtension` "h"
          jsonpath = outpath `addExtension` "json"
          ispcpath = outpath `addExtension` "kernels.ispc"
          ispcextension = "_ispc"
      (cprog, ispc) <- handleWarnings fcfg $ MulticoreISPC.compileProg versionString prog
      case mode of
        ToLibrary -> do
          let (header, impl, manifest) = MulticoreC.asLibrary cprog
          liftIO $ T.writeFile hpath $ cPrependHeader header
          liftIO $ T.writeFile cpath $ cPrependHeader impl
          liftIO $ T.writeFile ispcpath ispc
          liftIO $ T.writeFile jsonpath manifest
        ToExecutable -> do
          liftIO $ T.writeFile cpath $ cPrependHeader $ MulticoreC.asExecutable cprog
          liftIO $ T.writeFile ispcpath ispc
          runISPC ispcpath outpath cpath ispcextension ["-O3", "--woff"] ["-O3", "-std=c99"] ["-lm", "-pthread"]
        ToServer -> do
          liftIO $ T.writeFile cpath $ cPrependHeader $ MulticoreC.asServer cprog
          liftIO $ T.writeFile ispcpath ispc
          runISPC ispcpath outpath cpath ispcextension ["-O3", "--woff"] ["-O3", "-std=c99"] ["-lm", "-pthread"]

pythonCommon ::
  (CompilerMode -> String -> prog -> FutharkM (Warnings, T.Text)) ->
  FutharkConfig ->
  CompilerMode ->
  FilePath ->
  prog ->
  FutharkM ()
pythonCommon codegen fcfg mode outpath prog = do
  let class_name =
        case mode of
          ToLibrary -> takeBaseName outpath
          _ -> "internal"
  pyprog <- handleWarnings fcfg $ codegen mode class_name prog

  case mode of
    ToLibrary ->
      liftIO $ T.writeFile (outpath `addExtension` "py") $ pyPrependHeader pyprog
    _ -> liftIO $ do
      T.writeFile outpath $ "#!/usr/bin/env python3\n" <> pyPrependHeader pyprog
      perms <- liftIO $ getPermissions outpath
      setPermissions outpath $ setOwnerExecutable True perms

-- | The @futhark python@ action.
compilePythonAction :: FutharkConfig -> CompilerMode -> FilePath -> Action SeqMem
compilePythonAction fcfg mode outpath =
  Action
    { actionName = "Compile to PyOpenCL",
      actionDescription = "Compile to Python with OpenCL",
      actionProcedure = pythonCommon SequentialPy.compileProg fcfg mode outpath
    }

-- | The @futhark pyopencl@ action.
compilePyOpenCLAction :: FutharkConfig -> CompilerMode -> FilePath -> Action GPUMem
compilePyOpenCLAction fcfg mode outpath =
  Action
    { actionName = "Compile to PyOpenCL",
      actionDescription = "Compile to Python with OpenCL",
      actionProcedure = pythonCommon PyOpenCL.compileProg fcfg mode outpath
    }

-- | The typed views of the WASM heap, which the generated JavaScript
-- uses to move array data in and out of the module.
heapExports :: [String]
heapExports =
  [ "'HEAP8'",
    "'HEAP16'",
    "'HEAP32'",
    "'HEAP64'",
    "'HEAPU8'",
    "'HEAPU16'",
    "'HEAPU32'",
    "'HEAPU64'",
    "'HEAPF32'",
    "'HEAPF64'"
  ]

cmdEMCFLAGS :: [String] -> [String]
cmdEMCFLAGS def = maybe def words $ lookup "EMCFLAGS" unixEnvironment

-- | Options passed to @emcc@ by all WASM-based backends.
wasmFlags :: FilePath -> [String] -> [String] -> [String]
wasmFlags classpath runtime_methods expfuns =
  [ "--extern-post-js",
    classpath,
    -- Called by the generated JavaScript.
    "-sEXPORT_NAME=loadWASM",
    "-sWASM_BIGINT",
    -- Up to 2GiB; more would need unsigned pointers in JavaScript.
    "-sALLOW_MEMORY_GROWTH",
    "-sEXPORTED_RUNTIME_METHODS=["
      ++ intercalate "," ("'ccall'" : heapExports ++ runtime_methods)
      ++ "]",
    "-sEXPORTED_FUNCTIONS=[" ++ intercalate "," ("'_malloc'" : "'_free'" : expfuns) ++ "]"
  ]

runEMCC :: String -> String -> [String] -> [String] -> [String] -> FutharkM ()
runEMCC cpath outpath cflags_def ldflags extra_flags = do
  ret <-
    liftIO $
      runProgramWithExitCode
        "emcc"
        ( [cpath, "-o", outpath]
            ++ extra_flags
            ++ cmdCFLAGS cflags_def
            ++ cmdEMCFLAGS [""]
            -- The default LDFLAGS are always added.
            ++ ldflags
        )
        mempty
  case ret of
    Left err ->
      externalErrorS $ "Failed to run emcc: " ++ show err
    Right (ExitFailure code, _, emccerr) ->
      externalErrorS $
        "emcc failed with code "
          ++ show code
          ++ ":\n"
          ++ emccerr
    Right (ExitSuccess, _, _) ->
      pure ()

-- | How a WASM-based backend is compiled with emcc.
data WASMBackend = WASMBackend
  { wasmCFlags :: [String],
    wasmLDFlags :: [String],
    -- | Additional options for emcc.
    wasmEMCFlags :: [String],
    -- | Additional Emscripten runtime methods to export.
    wasmRuntimeMethods :: [String],
    -- | JavaScript that runs a server.
    wasmServer :: T.Text
  }

-- | Compile to the ES module @outpath.mjs@ with emcc.  Unless compiling a
-- library, @outpath@ is an executable that runs it as a server.
compileWASM ::
  WASMBackend ->
  CompilerMode ->
  FilePath ->
  (GC.CParts, T.Text, [String]) ->
  FutharkM ()
compileWASM backend mode outpath (cprog, jsprog, exps) = do
  let (_, impl, _) = GC.asLibrary cprog
  liftIO $ T.writeFile cpath $ cPrependHeader impl
  liftIO $ T.writeFile classpath $ jsprog <> extra
  runEMCC cpath mjspath (wasmCFlags backend) (wasmLDFlags backend) $
    wasmFlags classpath (wasmRuntimeMethods backend) exps ++ wasmEMCFlags backend
  when (mode /= ToLibrary) . liftIO $ do
    T.writeFile outpath $ wasmLauncher $ takeFileName mjspath
    perms <- getPermissions outpath
    setPermissions outpath $ setOwnerExecutable True perms
  where
    extra = case mode of
      ToLibrary -> GenericWASM.libraryExports
      _ -> wasmServer backend
    cpath = outpath `addExtension` "c"
    mjspath = outpath `addExtension` "mjs"
    classpath = outpath `addExtension` "class.js"

-- | A Node.js script that runs the given ES module.  Unlike the module
-- itself, it works whatever module type @package.json@ specifies.
wasmLauncher :: FilePath -> T.Text
wasmLauncher mjsname =
  T.unlines
    [ "#!/usr/bin/env node",
      "import(\"./\" + encodeURIComponent(" <> jsString <> "));"
    ]
  where
    jsString = T.decodeUtf8 $ BS.toStrict $ JSON.encode mjsname

-- | The @futhark wasm@ action.
compileCtoWASMAction :: FutharkConfig -> CompilerMode -> FilePath -> Action SeqMem
compileCtoWASMAction fcfg mode outpath =
  Action
    { actionName = "Compile to WebAssembly",
      actionDescription = "Compile to sequential WebAssembly",
      actionProcedure =
        compileWASM (cpuWASM ["-lm"]) mode outpath
          <=< handleWarnings fcfg . SequentialWASM.compileProg versionString
    }

-- | The @futhark wasm-multicore@ action.
compileMulticoreToWASMAction :: FutharkConfig -> CompilerMode -> FilePath -> Action MCMem
compileMulticoreToWASMAction fcfg mode outpath =
  Action
    { actionName = "Compile to WebAssembly",
      actionDescription = "Compile to multicore WebAssembly",
      actionProcedure =
        compileWASM (cpuWASM ["-lm", "-pthread"]) mode outpath
          <=< handleWarnings fcfg . MulticoreWASM.compileProg versionString
    }

cpuWASM :: [String] -> WASMBackend
cpuWASM ldflags =
  WASMBackend
    { wasmCFlags = ["-O3", "-msimd128"],
      wasmLDFlags = ldflags,
      wasmEMCFlags = [],
      wasmRuntimeMethods = [],
      wasmServer = GenericWASM.runServer
    }

-- | The @futhark webgpu@ action.
compileWebGPUAction :: FutharkConfig -> CompilerMode -> FilePath -> Action GPUMem
compileWebGPUAction fcfg mode outpath =
  Action
    { actionName = "Compile to WebGPU",
      actionDescription = "Compile to WebAssembly with WebGPU",
      actionProcedure =
        compileWASM webgpu mode outpath
          <=< handleWarnings fcfg . CWebGPU.compileProg versionString
    }
  where
    webgpu =
      WASMBackend
        { wasmCFlags = ["-O3", "-std=c99"],
          wasmLDFlags = ["-lm"],
          wasmEMCFlags =
            [ "--use-port=emdawnwebgpu",
              -- The emdawnwebgpu port is written in C++.
              "-sDEFAULT_TO_CXX",
              "-sASYNCIFY"
            ],
          wasmRuntimeMethods = ["'Asyncify'"],
          wasmServer = CWebGPU.runServer
        }

runWith ::
  Name ->
  (Prog rep -> Name -> [V.Value] -> IO (Either T.Text [V.Value])) ->
  Prog rep ->
  FutharkM ()
runWith entry_name f prog = do
  maybe_vs <- readValues <$> liftIO BS.getContents
  case maybe_vs of
    Nothing -> liftIO $ do
      hPutStrLn stderr "Malformed data on standard input."
      exitFailure
    Just vs -> do
      result <- liftIO $ f prog entry_name vs
      case result of
        Left err -> liftIO $ do
          T.hPutStrLn stderr err
          exitFailure
        Right vs' -> liftIO $ mapM_ (T.putStrLn . V.valueText) vs'

runSOACSAction :: Name -> Action SOACS
runSOACSAction entry_name =
  Action
    { actionName = "Run SOACS program",
      actionDescription = "Run program through the IR interpreter",
      actionProcedure = runWith entry_name runSOACS
    }

runGPUAction :: Name -> Action GPU
runGPUAction entry_name =
  Action
    { actionName = "Run GPU program",
      actionDescription = "Run program through the IR interpreter",
      actionProcedure = runWith entry_name runGPU
    }
