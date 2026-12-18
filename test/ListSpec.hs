module ListSpec (spec) where

import Lib (runProgram, runProgramWithLog)
import QQ (hsst)
import Test.Hspec
import TestUtil

spec :: Spec
spec = do
  describe "list literals" $ do
    it "prints one element per line" $
      [hsst| [1, 2, 3] |] `outputs` "1\n2\n3"

    it "works with list prims" $ do
      [hsst| [1, 2, 3] & map(plus(1)) & length |] `outputs` "3"
      [hsst| ["a", "b"] & unwords              |] `outputs` "a b"
      [hsst| ['a', 'b'] & map(codePoint)       |] `outputs` "U+0061\nU+0062"

    it "holds pairs" $
      [hsst| [(1, "a"), (2, "b")] |] `outputs` "1\ta\n2\tb"

    it "holds functions" $
      [hsst| [\x -> plus(x, 1), \x -> plus(x, 2)] & map(\f -> f(1)) |] `outputs` "2\n3"

    it "an empty list takes its element type from context" $
      [hsst| [words("a b"), []] & map(length) |] `outputs` "2\n0"

    it "zips against stdin" $
      runProgram "words |> zip([1, 2])" "a b" `shouldBeRight` "1\ta\n2\tb"

    it "tee renders a list Show-style" $
      runProgramWithLog "[1, 2] & tee" "" `shouldBe` Right ("1\n2", ["[1, 2]"])

  describe "list literal errors" $ do
    it "rejects mixed element types" $
      runProgram "[1, \"a\"]" "" `shouldBeLeftContaining` "cannot unify Int with String"

    it "rejects a trailing comma" $
      runProgram "[1,]" "" `shouldBeLeftContaining` "unexpected ']'"
