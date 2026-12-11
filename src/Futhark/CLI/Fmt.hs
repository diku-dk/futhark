-- | @futhark fmt@
module Futhark.CLI.Fmt (main) where

import Control.Monad (forM, unless)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Futhark.Fmt.Printer
import Futhark.Util.Options
import Futhark.Util.Pretty (AnsiStyle, Doc, docText, hPutDoc, putDoc)
import Language.Futhark
import Language.Futhark.Parser (SyntaxError (..))
import System.Exit
import System.IO

newtype FmtCfg = FmtCfg
  { cfgCheck :: Bool
  }

initialFmtCfg :: FmtCfg
initialFmtCfg = FmtCfg {cfgCheck = False}

fmtOptions :: [FunOptDescr FmtCfg]
fmtOptions =
  [ Option
      ""
      ["check"]
      (NoArg $ Right $ \cfg -> cfg {cfgCheck = True})
      "Check whether file is correctly formatted."
  ]

-- | Format a program, then either check that it was already formatted or pass
-- the result to the given action. Returns whether this succeeded.
fmtProg :: FmtCfg -> String -> T.Text -> (Doc AnsiStyle -> IO ()) -> IO Bool
fmtProg cfg fname s output =
  case fmtToDoc fname s of
    Left (SyntaxError loc err) -> do
      T.hPutStrLn stderr $ locText loc <> ":\n" <> prettyText err
      pure False
    Right doc
      | cfgCheck cfg ->
          if docText doc == s
            then pure True
            else do
              T.hPutStrLn stderr $ T.pack fname <> ": not formatted correctly."
              pure False
      | otherwise -> do
          output doc
          pure True

-- | Run @futhark fmt@.
main :: String -> [String] -> IO ()
main = mainWithOptions initialFmtCfg fmtOptions "[FILES]" $ \args cfg ->
  Just $ do
    oks <- case args of
      [] -> do
        s <- T.getContents
        pure <$> fmtProg cfg "<stdin>" s putDoc
      files -> forM files $ \file -> do
        s <- T.readFile file
        fmtProg cfg file s $ \doc -> withFile file WriteMode $ \h -> hPutDoc h doc
    unless (and oks) exitFailure
