module Language.Futhark.QueryTests (tests) where

import Data.Bifunctor (first)
import Data.Map qualified as M
import Data.Text qualified as T
import Futhark.FreshNames (newNameSource)
import Futhark.Util.Loc (Loc, srclocOf)
import Futhark.Util.Pretty (docText, prettyText)
import Language.Futhark.Core (locStr)
import Language.Futhark.Parser (SyntaxError (..), parseFuthark)
import Language.Futhark.Prop (maxIntrinsicTag)
import Language.Futhark.Query
import Language.Futhark.Semantic (Imports, mkInitialImport)
import Language.Futhark.TypeChecker (prettyTypeError)
import Language.Futhark.TypeChecker qualified as TypeChecker
import Test.Tasty
import Test.Tasty.HUnit

file :: FilePath
file = "query.fut"

-- | Type check a program, without making the prelude available to it.
checkProg :: T.Text -> Either T.Text Imports
checkProg src = do
  prog <- first syntaxErrorMsg $ parseFuthark file src
  (file_mod, _) <-
    first (docText . prettyTypeError) . snd $
      TypeChecker.checkProg [] (newNameSource $ maxIntrinsicTag + 1) name prog
  pure [(name, file_mod)]
  where
    name = mkInitialImport "query"

-- | A location in the test program, without the file name.
locText :: Loc -> T.Text
locText loc = T.replace (T.pack file <> ":") "" $ T.pack $ locStr $ srclocOf loc

-- | What a name is bound to, and where.
boundText :: BoundTo -> (T.Text, T.Text)
boundText b = (what, locText $ boundLoc b)
  where
    what = case b of
      BoundTerm t _ -> prettyText $ termBindingType t
      BoundType _ -> "type"
      BoundModule _ -> "module"
      BoundModuleType _ -> "module type"

-- | The name, its location, and what it is bound to.
type Answer = (T.Text, T.Text, Maybe (T.Text, T.Text))

-- | Query the position just after the @\@@ character, which is not itself part
-- of the program.
queryAtMark :: T.Text -> Either T.Text (Maybe Answer)
queryAtMark marked = do
  let (before, rest) = T.breakOn "@" marked
      line = T.count "\n" before + 1
      col = T.length (T.takeWhileEnd (/= '\n') before) + 1
  imports <- checkProg $ before <> T.drop 1 rest
  pure $ answer <$> atPos imports (Pos file line col 0)
  where
    answer (AtName qn b loc) =
      (prettyText qn, locText loc, boundText <$> b)

queryTest :: TestName -> [T.Text] -> Maybe Answer -> TestTree
queryTest desc ls expected =
  testCase desc $ queryAtMark (T.intercalate "\n" ls) @?= Right expected

-- | Expect a name with a known binding.
bound :: T.Text -> T.Text -> T.Text -> T.Text -> Maybe Answer
bound name loc what def = Just (name, loc, Just (what, def))

termTests :: TestTree
termTests =
  testGroup
    "Terms"
    [ queryTest
        "function parameter"
        ["def f (x: i32) = @x"]
        (bound "x" "1:18-19" "i32" "1:8-9"),
      queryTest
        "binding of function parameter"
        ["def f (@x: i32) = x"]
        (bound "x" "1:8-9" "i32" "1:8-9"),
      queryTest
        "end of name is exclusive"
        ["def f (x: i32) = (x@)"]
        Nothing,
      queryTest
        "literal"
        ["def f = @1i32"]
        Nothing,
      queryTest
        "top-level function"
        ["def f (x: i32) = x", "def g = @f 2"]
        (bound "f" "2:9-10" "(x: i32) -> i32" "1:1-19"),
      queryTest
        "let"
        ["def f (x: i32) = let y = x in @y"]
        (bound "y" "1:31-32" "i32" "1:22-23"),
      queryTest
        "in-place update"
        ["def f (xs: *[2]i32) = let @xs[0] = 1 in xs"]
        (bound "xs" "1:27-29" "[2]i32" "1:27-29"),
      queryTest
        "size parameter"
        ["def f [n] (_: [n]i32) = @n"]
        (bound "n" "1:25-26" "i64" "1:7-10"),
      queryTest
        "name bound by case"
        ["def f (o: #a i32 | #b) = match o case #a v -> @v case #b -> 0"]
        (bound "v" "1:47-48" "i32" "1:42-43"),
      queryTest
        "binding in case"
        ["def f (o: #a i32 | #b) = match o case #a @v -> v case #b -> 0"]
        (bound "v" "1:42-43" "i32" "1:42-43"),
      queryTest
        "binding of lambda parameter"
        ["def f = \\(@x: i32) -> x"]
        (bound "x" "1:11-12" "i32" "1:11-12"),
      queryTest
        "binding of local function parameter"
        ["def f = let g (@x: i32) = x in g 2"]
        (bound "x" "1:16-17" "i32" "1:16-17"),
      queryTest
        "binding of for loop variable"
        ["def f (n: i64) = loop acc = 0 for @i < n do acc + i"]
        (bound "i" "1:35-36" "i64" "1:35-36"),
      queryTest
        "binding of for-in loop variable"
        ["def f (xs: []i32) = loop acc = 0 for @x in xs do acc + x"]
        (bound "x" "1:38-39" "i32" "1:38-39"),
      queryTest
        "record field pun"
        ["def f (foo: i32) = {@foo, b = foo}"]
        (bound "foo" "1:21-24" "i32" "1:8-11"),
      queryTest
        "explicit record field"
        ["def f (foo: i32) = {foo, b = @foo}"]
        (bound "foo" "1:30-33" "i32" "1:8-11"),
      queryTest
        "binary operator"
        ["def (+.) (x: i32) (y: i32) = x", "def f = 1 @+. 2"]
        (bound "+." "2:11-13" "(x: i32) -> (y: i32) -> i32" "1:1-31"),
      queryTest
        "left operand of binary operator"
        ["def f (x: i32) = @x + 1"]
        (bound "x" "1:18-19" "i32" "1:8-9"),
      queryTest
        "operator section"
        ["def (+.) (x: i32) (y: i32) = x", "def f = @(+.)"]
        (bound "+." "2:9-13" "(x: i32) -> (y: i32) -> i32" "1:1-31")
    ]

typeTests :: TestTree
typeTests =
  testGroup
    "Types"
    [ queryTest
        "in parameter of top-level function"
        ["type t = i32", "def f (x: @t) = x"]
        (bound "t" "2:11-12" "type" "1:1-13"),
      queryTest
        "in return type"
        ["type t = i32", "def f (x: i32) : @t = x"]
        (bound "t" "2:18-19" "type" "1:1-13"),
      queryTest
        "in lambda parameter"
        ["type t = i32", "def f = \\(x: @t) -> x"]
        (bound "t" "2:14-15" "type" "1:1-13"),
      queryTest
        "in lambda return type"
        ["type t = i32", "def f = \\(x: i32) : @t -> x"]
        (bound "t" "2:21-22" "type" "1:1-13"),
      queryTest
        "in parameter of local function"
        ["type t = i32", "def f = let g (x: @t) = x in g 2"]
        (bound "t" "2:19-20" "type" "1:1-13"),
      queryTest
        "in type ascription"
        ["type t = i32", "def f = 2 : @t"]
        (bound "t" "2:13-14" "type" "1:1-13"),
      queryTest
        "size parameter of type abbreviation"
        ["type vec [n] 't = [@n]t"]
        (bound "n" "1:20-21" "i64" "1:10-13"),
      queryTest
        "type parameter of type abbreviation"
        ["type vec [n] 't = [n]@t"]
        (bound "t" "1:22-23" "type" "1:14-16")
    ]

moduleTests :: TestTree
moduleTests =
  testGroup
    "Modules"
    [ queryTest
        "module expression"
        ["module A = { def x = 1i32 }", "module B = @A"]
        (bound "A" "2:12-13" "module" "1:1-28"),
      queryTest
        "contents of open"
        ["def one = 1i32", "open { def w = @one }"]
        (bound "one" "2:16-19" "i32" "1:1-15"),
      queryTest
        "opened module"
        ["module A = { def x = 1i32 }", "open @A"]
        (bound "A" "2:6-7" "module" "1:1-28"),
      queryTest
        "module type in ascription"
        (modT <> ["module B = (A : @T)"])
        (bound "T" "3:17-18" "module type" "1:1-42"),
      queryTest
        "refined type"
        (modT <> ["module type U = T with @t = i32"])
        (bound "t" "3:24-25" "type" "1:19-25"),
      queryTest
        "refined type in ascription is bound in the module"
        (modT <> ["module B = (A : T with @t = i32)"])
        (bound "t" "3:24-25" "type" "2:14-26"),
      queryTest
        "type of refinement"
        (modT <> ["type u = i32", "module B = (A : T with t = @u)"])
        (bound "u" "4:28-29" "type" "3:1-13"),
      queryTest
        "name from ascribed module is bound in the module"
        (modT <> ["module B = (A : T)", "def y = @B.f"])
        (bound "B.f" "4:9-12" "(x: i32) -> i32" "2:27-45"),
      queryTest
        "module type of module lambda parameter"
        (modT <> ["module L = \\(P: @T) -> { def h = P.f }"])
        (bound "T" "3:17-18" "module type" "1:1-42"),
      queryTest
        "module type of functor parameter"
        (modT <> ["module G (P: @T) = { def h = P.f }"])
        (bound "T" "3:14-15" "module type" "1:1-42"),
      queryTest
        "name from functor argument is bound in the argument"
        (modT <> ["module G (P: T) = { open P }", "module N = G A", "def y = @N.f"])
        (bound "N.f" "5:9-12" "(x: i32) -> i32" "2:27-45"),
      queryTest
        "name from functor body is bound in the body"
        (modT <> ["module G (P: T) = { def h = P.f }", "module N = G A", "def y = @N.h"])
        (bound "N.h" "5:9-12" "P.t -> P.t" "3:21-32")
    ]
  where
    modT =
      [ "module type T = { type t val f : t -> t }",
        "module A = { type t = i32 def f (x: i32) = x }"
      ]

bindingsTests :: TestTree
bindingsTests =
  testCase "direct bindings occur once" $ do
    occurrences directBindings @?= Right 1
    fmap (> 1) (occurrences allBindings) @?= Right True
  where
    occurrences bindings =
      length . filter ((== "2:14-32") . locText . boundLoc) . M.elems . bindings
        <$> checkProg prog
    prog =
      T.unlines
        [ "module type T = { val f : i32 -> i32 }",
          "module A = { def f (x: i32) = x }",
          "module B = A : T",
          "module G (P: T) = { open P }",
          "module N = G A"
        ]

tests :: TestTree
tests =
  testGroup
    "QueryTests"
    [ termTests,
      typeTests,
      moduleTests,
      bindingsTests
    ]
