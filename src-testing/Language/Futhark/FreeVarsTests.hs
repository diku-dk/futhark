module Language.Futhark.FreeVarsTests (tests) where

import Data.Set qualified as S
import Language.Futhark
import Language.Futhark.SyntaxTests ()
import Test.Tasty
import Test.Tasty.HUnit

var :: VName -> StructType -> Exp
var v t = Var (qualName v) (Info t) mempty

tests :: TestTree
tests =
  testGroup
    "FreeVarsTests"
    [ -- The type of a let-expression is the type of its body, and so may
      -- mention the sizes bound by the let.
      testCase "let-bound size in type of let" $
        let e =
              AppExp
                ( LetPat
                    [SizeBinder "n_1" mempty]
                    (Id "xs_2" (Info "[n_1]i32") mempty)
                    (var "ys_3" "[m_4]i32")
                    (var "xs_2" "[n_1]i32")
                    mempty
                )
                (Info (AppRes "[n_1]i32" []))
         in fvVars (freeInExpAndTypes e) @?= S.fromList ["ys_3", "m_4"]
    ]
