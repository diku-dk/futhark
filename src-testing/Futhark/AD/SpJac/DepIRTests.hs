module Futhark.AD.SpJac.DepIRTests (tests) where

import Control.Monad.State.Strict (evalState)
import Data.Map.Strict qualified as M
import Futhark.AD.SpJac.DepIR
import Futhark.AD.SpJac.SpJacM
import Futhark.IR.SOACS (BinOp (..))
import Futhark.MonadFreshNames (VNameSource)
import Futhark.SoP.ComplexSym.Symbol qualified as Sym
import Futhark.SoP.SoP
import Language.Futhark.Core (VName (..), nameFromString)
import Language.Futhark.Primitive (IntType (..), Overflow (..))
import Test.Tasty
import Test.Tasty.HUnit

type TestDom = M.Map VName DomRange

tests :: TestTree
tests =
  testGroup
    "Futhark.AD.SpJac.DepIRTests"
    [ testCase "binary operation intersects independently partitioned domains" $ do
        let i = vname "i" 0
            global = oneDimDom i 0 5
            left =
              DisjSoP
                [ piece i 0 2 1,
                  piece i 3 5 2
                ]
            right =
              DisjSoP
                [ piece i 0 1 10,
                  piece i 2 5 20
                ]
            expected =
              [ piece i 0 1 11,
                piece i 2 2 21,
                piece i 3 5 22
              ]
            actual = applyAdd global left right
        assertDisj expected actual,
      testCase "equal-valued adjacent intervals merge" $ do
        let i = vname "i" 1
            global = oneDimDom i 0 5
            input = DisjSoP [piece i 0 2 5, piece i 3 5 5]
        assertJustSoP (intSop 10) $ applyAdd global input (JustSoP $ intSop 5),
      testCase "point interval merges when substitution makes values equal" $ do
        let i = vname "i" 2
            global = oneDimDom i 0 5
            iSop = sym2SoP $ Sym.Var i
            input =
              DisjSoP
                [ (oneDimDom i 0 0, intSop 7),
                  (oneDimDom i 1 5, intSop 7 .+. iSop)
                ]
        assertJustSoP (intSop 7 .+. iSop) $ applyAdd global input (JustSoP $ intSop 0),
      testCase "point interval remains separate when specialization differs" $ do
        let i = vname "i" 3
            global = oneDimDom i 0 5
            iSop = sym2SoP $ Sym.Var i
            expected =
              [ (oneDimDom i 0 0, intSop 7),
                (oneDimDom i 1 5, intSop 8 .+. iSop)
              ]
            input = DisjSoP expected
        assertDisj expected $ applyAdd global input (JustSoP $ intSop 0),
      testCase "repeated merges collapse a rectangular partition" $ do
        let i = vname "i" 4
            j = vname "j" 5
            global =
              M.fromList
                [ (i, DomRange (intSop 0) (intSop 5)),
                  (j, DomRange (intSop 0) (intSop 3))
                ]
            left =
              DisjSoP
                [ (oneDimDom i 0 2, intSop 3),
                  (oneDimDom i 3 5, intSop 3)
                ]
            right =
              DisjSoP
                [ (oneDimDom j 0 1, intSop 4),
                  (oneDimDom j 2 3, intSop 4)
                ]
        assertJustSoP (intSop 7) $ applyAdd global left right
    ]

-- Run one SpJacM action with an empty scope and algebra environment, following
-- the small runner pattern used by the AlgebraPC SoP/FM tests.
runSpJacTest :: SpJacM a -> a
runSpJacTest action =
  evalState
    (runSpJacM mempty (SpJacEnv mempty mempty) action)
    (mempty :: VNameSource)

applyAdd :: TestDom -> ScalInd -> ScalInd -> ScalInd
applyAdd global left right =
  runSpJacTest $
    applyBinOp2Scal (Add Int64 OverflowWrap) (vname "result" 100) global left right

-- A one-iterator refinement [lower, upper], inclusive at both ends.
oneDimDom :: VName -> Integer -> Integer -> TestDom
oneDimDom i lower upper =
  M.singleton i $ DomRange (intSop lower) (intSop upper)

-- A test piece whose value is an integer constant.
piece :: VName -> Integer -> Integer -> Integer -> (TestDom, SoP Sym.Symbol)
piece i lower upper value = (oneDimDom i lower upper, intSop value)

intSop :: Integer -> SoP Sym.Symbol
intSop = int2SoP

vname :: String -> Int -> VName
vname base tag = VName (nameFromString base) tag

assertJustSoP :: SoP Sym.Symbol -> ScalInd -> Assertion
assertJustSoP expected actual =
  case actual of
    JustSoP sop -> sop @?= expected
    DisjSoP _ -> assertFailure "expected JustSoP, got DisjSoP"

assertDisj :: [(TestDom, SoP Sym.Symbol)] -> ScalInd -> Assertion
assertDisj expected actual =
  case actual of
    JustSoP _ -> assertFailure "expected DisjSoP, got JustSoP"
    DisjSoP pieces -> pieces @?= expected

-- run tests with: $ cabal run unit -- --pattern='Futhark.AD.SpJac.DepIRTests'
