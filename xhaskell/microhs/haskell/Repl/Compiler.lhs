This module is the compilation core of the REPL pipeline. It turns synthesized source text into executable internal form and then resolves selected bindings for evaluation against cached module context.

Conceptually, it defines two transformations: a compile step
$\Gamma : (C, src) \mapsto (cmdl, C', \Sigma')$
and an execution step
$\rho : (C', cmdl, ident) \mapsto IO()$.
The first advances cache and symbols; the second realizes runtime effect by translating the chosen identifier through the accumulated binding map.

By isolating these operations, the surrounding executor can compose behaviors (define, run, probe) without duplicating compiler plumbing, and performance work can focus on cache evolution rather than call-site rewrites.

\begin{code}
module Repl.Compiler (
  compileModule,
  runAction,
  runResultName,
  runResultIdent,
  runBlock
) where
import qualified Prelude ()
import MHSPrelude
import MicroHs.Compile (Cache, addPreludeImport, compileInteractive, compileToCombinators)
import MicroHs.CompileCache (cachedModules)
import MicroHs.Desugar (LDef)
import MicroHs.Exp (Exp(Var))
import MicroHs.Ident (Ident, mkIdent, qualIdent)
import MicroHs.Parse (parse, pTopModule)
import MicroHs.StateIO (runStateIO)
import MicroHs.TypeCheck (TModule(..), tBindingsOf, Symbols)
import MicroHs.Translate (translateMap, translateWithMap)
import Unsafe.Coerce (unsafeCoerce)
import Repl.Context
import Repl.Error
import Repl.Utils
\end{code}

\verb|runResultName| is the stable binding name used for generated run wrappers. Using a fixed symbol keeps downstream execution logic simple and deterministic.

\begin{code}
runResultName :: String
runResultName = "runResult"
\end{code}

\verb|runResultIdent| is the identifier form of \verb|runResultName|. It is precomputed to avoid repeated conversions when invoking compiled actions.

\begin{code}
runResultIdent :: Ident
runResultIdent = mkIdent runResultName
\end{code}

\verb|runBlock| wraps a statement in a synthetic \verb|IO ()| binding named \verb|runResult|. The wrapper ensures execution uses \verb|_printOrRun| consistently.

\begin{code}
runBlock :: String -> String
runBlock stmt = unlines
  [ runResultName ++ " :: IO ()"
  , runResultName ++ " = _printOrRun ("
  , indent stmt
  , "  )"
  ]
\end{code}

\verb|compileModule| parses and compiles source in the current REPL context. It runs the MicroHs compile pipeline with existing cache and returns compiled module, updated cache, and symbols.

\begin{code}
compileModule :: ReplCtx -> String -> IO (Either ReplError (TModule [LDef], Cache, Symbols))
compileModule ctx src =
  case parse pTopModule "<repl>" src of
    Left perr -> pure (Left (ReplParseError (show perr)))
    Right mdl -> do
      r <- runStateIO (compileInteractive (rcFlags ctx) (addPreludeImport mdl)) (rcCache ctx)
      let ((dmdl, syms, _), cache') = r
          cmdl = compileToCombinators dmdl
      pure (Right (cmdl, cache', syms))
\end{code}

\verb|runAction| executes one compiled identifier in IO. It builds a translation map from cached modules, resolves the target variable, and runs it as an \verb|IO ()| action.

\begin{code}
runAction :: Cache -> TModule [LDef] -> Ident -> IO (Either ReplError ())
runAction cache cmdl ident = do
  let defs      = tBindingsOf cmdl
      baseMap   = translateMap $ concatMap tBindingsOf (cachedModules cache)
      actionAny = translateWithMap baseMap (defs, Var (qualIdent (tModuleName cmdl) ident))
      action    = unsafeCoerce actionAny :: IO ()
  action
  pure (Right ())
\end{code}
