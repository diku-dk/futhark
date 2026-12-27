module Futhark.IR.SOACS.SOACTests (tests) where

import Data.String (fromString)
import Futhark.IR.Aliases
import Futhark.IR.SOACS
import Futhark.IR.SOACSTests ()
import Test.Tasty
import Test.Tasty.HUnit

fromLines :: [String] -> SOAC SOACS
fromLines = fromString . unlines

-- We may construct some SOACs that are technically illegal because they have
-- both prelambda and postlambda without any scan/reduce operators.
tests :: TestTree
tests =
  testGroup
    "SOACTests"
    [ testGroup
        "consumedInSOAC"
        [ testCase "consumption in prelambda" $
            consumedInOp
              ( addOpAliases mempty $
                  fromLines
                    [ "map(n_0, {arr_1},",
                      "\\{arg_2: [n_0]i32} : {[n_0]i32} ->",
                      "let {res_3 : [n_0]i32} = arg_2 with [0i64] = 0i32",
                      "in {res_3},",
                      "\\{arg_4: [n_0]i32} : {[n_0]i32} -> {arg_4})"
                    ]
              )
              @?= oneName "arr_1",
          testCase "consumption in postlambda" $
            consumedInOp
              ( addOpAliases mempty $
                  fromLines
                    [ "map(n_0, {arr_1},",
                      "\\{arg_2: [n_0]i32} : {[n_0]i32} -> {arg_2},",
                      "\\{arg_3: [n_0]i32} : {[n_0]i32} ->",
                      "let {res_4 : [n_0]i32} = arg_3 with [0i64] = 0i32",
                      "in {res_4})"
                    ]
              )
              @?= oneName "arr_1"
        ]
    ]
