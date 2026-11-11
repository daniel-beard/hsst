module Prims
  ( primSchemes,
    primNames,
    primHelpEntries,
    lookupImpl,
  )
where

import Control.Monad (filterM, (>=>))
import Control.Monad.RWS.Strict (get, put, tell)
import Core
import qualified Data.ByteString.Base64 as B64
import Data.Char (toLower, toUpper)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.ICU (Regex)
import qualified Data.Text.ICU as ICUB
import qualified Data.Text.ICU.Regex as ICUR
import qualified Data.Text.Unsafe as TU
import qualified Data.Text.ICU.Char as ICU
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Type.Equality ((:~:) (Refl))
import Eval (render)
import Infer (Scheme (..))
import Interp (Interp, InterpS(..))
import PrimDoc (PrimDoc)
import QQ (doc)
import Syntax
import Text.Printf
import System.IO.Unsafe (unsafePerformIO)

-- Type-variable identifiers used inside primitive schemes. They live in
-- the same TVar namespace as inference; we just pick small numbers and
-- let `instantiate` rename them on every use.
a, b, c, d :: TVar
a = 0
b = 1
c = 2
d = 3

-- (a, b) of two scheme variables.
tyPair :: TVar -> TVar -> UType
tyPair x y = TyPair (TyVar x) (TyVar y)

-- One row per primitive
-- Arrows are Kleisli arrow - see `Interp`
data Prim = Prim
  { primName_ :: Name,
    -- ^ Name
    primScheme_ :: Scheme,
    -- ^ Type scheme (used by inference)
    primImpl_ :: forall t. Ty t -> Maybe t,
    -- ^ Returns implementation iff the requested monomorphic type matches.
    primDoc_ :: Maybe PrimDoc
    -- ^ Help documentation (for `hsst -h`)
  }

-- An undocumented primitive. Add docs with `documented`.
prim :: Name -> Scheme -> (forall t. Ty t -> Maybe t) -> Prim
prim name sc impl = Prim name sc impl Nothing

-- Attach help text, written with the `doc` quasi quoter:
--
-- > prim "swap" ... implSwap
-- >   `documented` [doc| ... |],
documented :: Prim -> PrimDoc -> Prim
documented p pd = p { primDoc_ = Just pd }
infixl 0 `documented`

-- Monomorphic-prim helper: dispatcher that succeeds only when the
-- requested type matches the impl's known type.
mono :: forall s. Ty s -> s -> (forall t. Ty t -> Maybe t)
mono expected impl reqTy = case cmpTy expected reqTy of
  Just Refl -> Just impl
  Nothing   -> Nothing

-- Build a monomorphic primitive from a single source of truth: its concrete `Ty`. 
-- The inference Scheme is derived from it (no quantified variables),
-- and the dispatcher is `mono` against the same type, so the type is written exactly once.
monoPrim :: forall s. Name -> Ty s -> s -> Prim
monoPrim name ty impl =
  prim name (monoScheme ty) (mono ty impl)

-- Inference scheme for a monomorphic type. No qualitifed variables here.
monoScheme :: Ty s -> Scheme
monoScheme ty = Scheme [] (tyToUType ty)

-- Lift pure Haskell function into kleisli arrow that runs no effects.
-- E.g. `words` is an ordinary curried func, which needs to be wrapped.
-- `k1` & `k2` wraps the func so it matches the shape the runtime expects: `(a -> Interp b)`
k1 :: (a -> b) -> (a -> Interp b)
k1 f = pure . f

k2 :: (a -> b -> c) -> (a -> Interp (b -> Interp c))
k2 f x = pure $ k1 $ f x

k3 :: (a -> b -> c -> d) -> (a -> Interp (b -> Interp (c -> Interp d)))
k3 f x = pure $ k2 $ f x

-- Lift a [Char] threading kleisli (mapM, filterM, …) on Text
onStr :: (g -> [Char] ~> [Char]) -> (g ~> T.Text ~> T.Text)
onStr h = k1 (\g s -> T.pack <$> h g (T.unpack s))

-- (a -> b) -> (b -> c) -> (a -> c). Shared by `compose` and the `|>` operator.
composeScheme :: Scheme
composeScheme =
  Scheme [a, b, c] $ (TyVar a ::-> TyVar b) ::-> (TyVar b ::-> TyVar c) ::-> (TyVar a ::-> TyVar c)

prims :: [Prim]
prims =
  -- Pipeline plumbing
  [ prim "compose" composeScheme implCompose,
    -- `|>` is the same function as compose; separate for inference diagnostics.
    -- Not a valid identifier, can only ever be emitted by the parser desugaring `|>`.
    prim "|>" composeScheme implCompose,
    -- tee: render the current value (Show-style, to the Writer) and pass it through.
    prim
      "tee"
      (Scheme [a] $ TyVar a ::-> TyVar a) implTee,
    prim "id" (Scheme [a] $ TyVar a ::-> TyVar a) implId,
    -- Swap a function's first two arguments, useful for partial application.
    prim "flip"
      (Scheme [a, b, c] $ (TyVar a ::-> TyVar b ::-> TyVar c) ::-> TyVar b ::-> TyVar a ::-> TyVar c)
      implFlip,
    -- Pairs
    -- Desugared from an `(x, y)` literal, not a valid identifier so we don't have to worry about shadowing.
    prim "(,)"  pairScheme implPair,
    prim "pair" pairScheme implPair
      `documented` [doc|
        Makes a pair from two values. The callable form of a `(x, y)` literal

        >>> pair(1, "a")
        (1, "a")
      |],
    -- Lists
    -- Desugared from a `[x, y]` literal, not valid identifiers.
    prim "[]"  (Scheme [a] $ TyList (TyVar a)) implNil,
    prim "(:)" (Scheme [a] $ TyVar a ::-> TyList (TyVar a) ::-> TyList (TyVar a)) implCons,
    -- Desugared from a lambda binding `\(x, y) ->`, not a valid identifier so we don't have to worry about shadowing.
    prim "\\(,)"   uncurryScheme implUncurry,
    prim "uncurry" uncurryScheme implUncurry
      `documented` [doc|
        Turns a function of two arguments into a function on a pair

        >>> uncurry(plus, (2, 3))
        5
      |],
    prim "curry"
      (Scheme [a, b, c] $ (tyPair a b ::-> TyVar c) ::-> TyVar a ::-> TyVar b ::-> TyVar c)
      implCurry
      `documented` [doc|
        Turns a function on a pair into a function of two arguments

        >>> curry(fst, 1, 2)
        1
      |],
    prim "fst"  (Scheme [a, b] $ tyPair a b ::-> TyVar a) implFst
      `documented` [doc|
        The first value of a pair

        >>> fst((1, "a"))
        1
      |],
    prim "snd"  (Scheme [a, b] $ tyPair a b ::-> TyVar b) implSnd
      `documented` [doc|
        The second value of a pair

        >>> snd((1, "a"))
        "a"
      |],
    prim "swap" (Scheme [a, b] $ tyPair a b ::-> tyPair b a) implSwap
      `documented` [doc|
        Swaps the order of the two values in a pair

        >>> swap(("1", 2))
        (2, "1")
      |],
    prim "first"
      (Scheme [a, b, c] $ (TyVar a ::-> TyVar c) ::-> tyPair a b ::-> tyPair c b)
      implFirst
      `documented` [doc|
        Applies a function to the first value of a pair

        >>> ("ab", 1) & first(uppercase)
        ("AB", 1)
      |],
    prim "second"
      (Scheme [a, b, c] $ (TyVar b ::-> TyVar c) ::-> tyPair a b ::-> tyPair a c)
      implSecond
      `documented` [doc|
        Applies a function to the second value of a pair

        >>> ("ab", true) & second(not)
        ("ab", false)
      |],
    prim "bimap"
      (Scheme [a, b, c, d] $
          (TyVar a ::-> TyVar c) ::-> (TyVar b ::-> TyVar d) ::-> tyPair a b ::-> tyPair c d)
      implBimap
      `documented` [doc|
        Applies one function to the first value of a pair, and another to the second

        >>> ("ab", "xyz") & bimap(uppercase, length)
        ("AB", 3)
      |],
    prim "both"
      (Scheme [a, b] $ (TyVar a ::-> TyVar b) ::-> tyPair a a ::-> tyPair b b)
      implBoth
      `documented` [doc|
        Applies the same function to both values of a pair

        >>> ("ab", "xyz") & both(length)
        (2, 3)
      |],
    prim "fanout"
      (Scheme [a, b, c] $ (TyVar a ::-> TyVar b) ::-> (TyVar a ::-> TyVar c) ::-> TyVar a ::-> tyPair b c)
      implFanout
      `documented` [doc|
        Runs two functions on the same input and pairs up the results.
        The left function runs first, so `fanout(match(/(\w+)@/), group(1))` sees match's captures

        >>> "ab" & fanout(uppercase, length)
        ("AB", 2)
      |],
    prim "zip"
      (Scheme [a, b] $ TyList (TyVar a) ::-> TyList (TyVar b) ::-> TyList (tyPair a b))
      implZip
      `documented` [doc|
        Pairs up two lists element by element, stopping at the end of the shorter one

        >>> zip(words("a b c"), words("x y"))
        [("a", "x"), ("b", "y")]
      |],
    prim "unzip"
      (Scheme [a, b] $ TyList (tyPair a b) ::-> TyPair (TyList (TyVar a)) (TyList (TyVar b)))
      implUnzip
      `documented` [doc|
        Splits a list of pairs into a pair of lists

        >>> unzip(zip(words("a b"), words("x y")))
        (["a", "b"], ["x", "y"])
      |],
    -- String
    monoPrim "words"      (TyStrT :-> TyListT TyStrT) (k1 T.words),
    monoPrim "unwords"    (TyListT TyStrT :-> TyStrT) (k1 T.unwords),
    monoPrim "lines"      (TyStrT :-> TyListT TyStrT) (k1 T.lines)
      `documented` [doc|
        Split a String into a List of lines.

        >>> "a\nb\nc" & lines
        ["a", "b", "c"]
      |],
    monoPrim "unlines"    (TyListT TyStrT :-> TyStrT) (k1 T.unlines),
    -- Scalar string ops
    monoPrim "uppercase"  (TyStrT :-> TyStrT) (k1 T.toUpper),
    monoPrim "lowercase"  (TyStrT :-> TyStrT) (k1 T.toLower),
    monoPrim "inspect"    (TyStrT :-> TyListT TyStrT) (k1 $ map (T.pack . ICU.charName) . T.unpack),
    -- Char ops -- pair these with map/filter to work per character
    monoPrim "uppercase"  (TyCharT :-> TyCharT) (k1 toUpper),
    monoPrim "lowercase"  (TyCharT :-> TyCharT) (k1 toLower),
    -- Unicode character name, e.g. 'a' -> "LATIN SMALL LETTER A".
    -- "" for unnamed code points.
    monoPrim "charName"   (TyCharT :-> TyStrT) (k1 (T.pack . ICU.charName))
    `documented` [doc|
      Unicode character name.
      Returns "" for unnamed code points.

      >>> 'a' & charName
      "LATIN SMALL LETTER A"
    |],
    monoPrim "codePoint"  (TyCharT :-> TyStrT) (k1 $ T.pack . printf "U+%04X"),
    monoPrim "base64"     (TyStrT :-> TyStrT) (k1 b64encode)
      `documented` [doc|
        Base64 an input String

        >>> base64("hello world")
        "aGVsbG8gd29ybGQ="
      |],
    monoPrim "unbase64"   (TyStrT :-> TyStrT) (k1 b64decode),
    -- Regex ops
    -- Regex first so a partial application `matches(/foo/)` is a String -> Bool
    monoPrim "matches" (TyRegexT :-> TyStrT :-> TyBoolT) (k2 (\rx s -> isJust (ICUB.find rx s))),
    -- Regex -> Replacement -> Text to operate on -> Return
    monoPrim "gsub" (TyRegexT :-> TyStrT :-> TyStrT :-> TyStrT) (k3 gsub),
    -- match - runs the regex, records capture groups in interpreter State.
    -- returns whole match or "" if no match
    prim "match" (monoScheme matchTy) implMatch,
    -- group: retrieves a previous capture group recorded by the most recent `match`
    prim "group" (monoScheme groupTy) implGroup,
    monoPrim "take" (TyIntT :-> TyStrT :-> TyStrT) (k2 T.take),
    prim
      "take"
      -- Int -> [a] -> [a]
      (Scheme [a] $ TyInt ::-> (TyList (TyVar a) ::-> TyList (TyVar a)))
      implTake,
    monoPrim "drop" (TyIntT :-> TyStrT :-> TyStrT) (k2 T.drop),
    prim
      "drop"
      -- Int -> [a] -> [a]
      (Scheme [a] $ TyInt ::-> (TyList (TyVar a) ::-> TyList (TyVar a)))
      implDrop,
    monoPrim "length" (TyStrT :-> TyIntT) (k1 T.length),
    prim
      "length"
      -- [a] -> Int
      (Scheme [a] $ TyList (TyVar a) ::-> TyInt)
      implLength
      `documented` [doc|
        Length of a list.

        >>> ["a", "b", "c"] & length
        3
      |],
    -- Grapheme cluster aware reverse specialized for String
    monoPrim "reverse" (TyStrT :-> TyStrT) (k1 graphemeReverse),
    -- `[a] -> [a]` element-wise reverse
    prim
      "reverse"
      (Scheme [a] $ TyList (TyVar a) ::-> TyList (TyVar a))
      implReverse
      `documented` [doc|
        Reverse a List

        >>> [1, 2, 3] & reverse
        [3, 2, 1]
      |],
    -- Char-wise map/filter specialized for String.
    monoPrim "map"
      ((TyCharT :-> TyCharT) :-> TyStrT :-> TyStrT)
      (onStr mapM),
    prim
      "map"
      -- (a -> b) -> [a] -> [b]
      (Scheme [a, b] $
          (TyVar a ::-> TyVar b) ::-> (TyList (TyVar a) ::-> TyList (TyVar b))
      )
      implMap,
    monoPrim "filter"
      ((TyCharT :-> TyBoolT) :-> TyStrT :-> TyStrT)
      (onStr filterM),
    prim
      "filter"
      -- (a -> b) -> [a] -> [a]
      (Scheme [a] $
          (TyVar a ::-> TyBool) ::-> (TyList (TyVar a) ::-> TyList (TyVar a))
      )
      implFilter,
    -- Int ops
    monoPrim "plus" (TyIntT :-> (TyIntT :-> TyIntT)) (k2 (+))
      `documented` [doc|
        Add two Int values together

        >>> plus(3, 6)
        9
      |],
    monoPrim "minus" (TyIntT :-> (TyIntT :-> TyIntT)) (k2 (flip (-)))
      `documented` [doc|
        Subtract the first Int from the second.
        Flipped so that partial application is more natural.

        >>> minus(3, 5)
        2
        >>> 5 & minus(3)
        2
      |],
    -- Bool ops
    monoPrim "not" (TyBoolT :-> TyBoolT) (k1 Prelude.not)
      `documented` [doc|
        Boolean 'not'

        >>> not(true)
        false
      |]
  ]

type a ~> b = a -> Interp b
infixr 1 ~>

-- Map of names to type scheme lists, so prims can be overloaded.
primSchemes :: Map Name [Scheme]
primSchemes = Map.fromListWith (flip (++)) [(primName_ p, [primScheme_ p]) | p <- prims]

primNames :: Set Name
primNames = Set.fromList (map primName_ prims)

-- Each overload's scheme and docs, in declaration order. Used by `hsst -h`.
primHelpEntries :: Map Name [(Scheme, Maybe PrimDoc)]
primHelpEntries =
  Map.fromListWith (flip (<>)) [(primName_ p, [(primScheme_ p, primDoc_ p)]) | p <- prims]

-- Find an implementation for the given name that matches the requested runtime type.
-- Fallthrough to next when no match.
lookupImpl :: forall t. Name -> Ty t -> Maybe t
lookupImpl name reqTy = go prims
  where
    go [] = Nothing
    go (p : rest)
      | primName_ p == name = case primImpl_ p reqTy of
          Just impl -> Just impl
          Nothing   -> go rest
      | otherwise = go rest

-- Reverse a string by grapheme cluster rather than by Char
graphemeReverse :: T.Text -> T.Text
graphemeReverse =
  mconcat
    . reverse
    . map ICUB.brkBreak
    . ICUB.breaks (ICUB.breakCharacter ICUB.Current)

b64encode :: T.Text -> T.Text
b64encode = TE.decodeUtf8 . B64.encode . TE.encodeUtf8

b64decode :: T.Text -> T.Text
b64decode s = case B64.decode (TE.encodeUtf8 s) of
  Right bs -> TE.decodeUtf8 bs
  Left e   -> error $ "unbase64: " ++ e

-- Concrete types for the regex group prims (also the single source for their inference schemes via `monoScheme`). 
-- The index is the Kleisli runtime type: each source-level arrow contributes an `Interp` in the value's type.
matchTy :: Ty (Regex ~> T.Text ~> T.Text)
matchTy = TyRegexT :-> TyStrT :-> TyStrT

groupTy :: Ty (Int ~> T.Text ~> T.Text)
groupTy = TyIntT :-> TyStrT :-> TyStrT

-- Polymorphic-prim dispatchers.
-- Each pattern-matches the requested Ty to recover the witnesses for the type variables,
-- then returns a fully monomorphic runtime value.
-- Arrows in the result are kleisli arrows in `Interp`
-- (`compose` becomes kleisli composition, `map` becomes `mapM`, etc.)

implCompose :: forall t. Ty t -> Maybe t
implCompose ((a1 :-> b1) :-> (b2 :-> c1) :-> a2 :-> c2) = do
    Refl <- cmpTy a1 a2
    Refl <- cmpTy b1 b2
    Refl <- cmpTy c1 c2
    pure $ k2 (>=>)
implCompose _ = Nothing

implMap :: forall t. Ty t -> Maybe t
implMap ((a1 :-> b1) :-> TyListT a2 :-> TyListT b2) = do
    Refl <- cmpTy a1 a2
    Refl <- cmpTy b1 b2
    pure $ k1 mapM
implMap _ = Nothing

implFilter :: forall t. Ty t -> Maybe t
implFilter ((a1 :-> TyBoolT) :-> TyListT a2 :-> TyListT a3) = do
    Refl <- cmpTy a1 a2
    Refl <- cmpTy a1 a3
    pure $ k1 filterM
implFilter _ = Nothing

implTake :: forall t. Ty t -> Maybe t
implTake (TyIntT :-> TyListT a1 :-> TyListT a2) = do
  Refl <- cmpTy a1 a2
  pure $ k2 take
implTake _ = Nothing

implDrop :: forall t. Ty t -> Maybe t
implDrop (TyIntT :-> TyListT a1 :-> TyListT a2) = do
  Refl <- cmpTy a1 a2
  pure $ k2 drop
implDrop _ = Nothing

implLength :: forall t. Ty t -> Maybe t
implLength (TyListT _a :-> TyIntT) = Just $ k1 length
implLength _ = Nothing

implReverse :: forall t. Ty t -> Maybe t
implReverse (TyListT a1 :-> TyListT a2) = do
  Refl <- cmpTy a1 a2
  pure $ k1 reverse
implReverse _ = Nothing

-- tee: a -> a, writes the rendered value back into the InterpW
-- TODO: Could be actual IO in future, but pure for now & rendered later.
implTee :: forall t. Ty t -> Maybe t
implTee (a1 :-> a2) = do
  Refl <- cmpTy a1 a2
  pure (\x -> do tell [render a1 x]; pure x)
implTee _ = Nothing

-- a -> a
implId :: forall t. Ty t -> Maybe t
implId (a1 :-> a2) = do
  Refl <- cmpTy a1 a2
  pure (k1 id)
implId _ = Nothing

-- (a -> b -> c) -> b -> a -> c
implFlip :: forall t. Ty t -> Maybe t
implFlip ((a1 :-> b1 :-> c1) :-> b2 :-> a2 :-> c2) = do
  Refl <- cmpTy a1 a2
  Refl <- cmpTy b1 b2
  Refl <- cmpTy c1 c2
  pure (\f -> pure (\y -> pure (\x -> f x >>= ($ y))))
implFlip _ = Nothing

-- a -> b -> (a, b)
pairScheme :: Scheme
pairScheme = Scheme [a, b] $ TyVar a ::-> TyVar b ::-> tyPair a b

-- (a -> b -> c) -> (a, b) -> c
uncurryScheme :: Scheme
uncurryScheme = Scheme [a, b, c] $ (TyVar a ::-> TyVar b ::-> TyVar c) ::-> tyPair a b ::-> TyVar c

-- a -> b -> (a, b)
implPair :: forall t. Ty t -> Maybe t
implPair (a1 :-> b1 :-> TyPairT a2 b2) = do
  Refl <- cmpTy a1 a2
  Refl <- cmpTy b1 b2
  pure (k2 (,))
implPair _ = Nothing

-- (a -> b -> c) -> (a, b) -> c
implUncurry :: forall t. Ty t -> Maybe t
implUncurry ((a1 :-> b1 :-> c1) :-> TyPairT a2 b2 :-> c2) = do
  Refl <- cmpTy a1 a2
  Refl <- cmpTy b1 b2
  Refl <- cmpTy c1 c2
  pure $ k1 (\f (x, y) -> f x >>= ($ y))
implUncurry _ = Nothing

-- ((a, b) -> c) -> a -> b -> c
implCurry :: forall t. Ty t -> Maybe t
implCurry ((TyPairT a1 b1 :-> c1) :-> a2 :-> b2 :-> c2) = do
  Refl <- cmpTy a1 a2
  Refl <- cmpTy b1 b2
  Refl <- cmpTy c1 c2
  pure (\f -> pure (\x -> pure (\y -> f (x, y))))
implCurry _ = Nothing

-- (a, b) -> a
implFst :: forall t. Ty t -> Maybe t
implFst (TyPairT a1 _ :-> a2) = do
  Refl <- cmpTy a1 a2
  pure (k1 fst)
implFst _ = Nothing

-- (a, b) -> b
implSnd :: forall t. Ty t -> Maybe t
implSnd (TyPairT _ b1 :-> b2) = do
  Refl <- cmpTy b1 b2
  pure (k1 snd)
implSnd _ = Nothing

-- (a, b) -> (b, a)
implSwap :: forall t. Ty t -> Maybe t
implSwap (TyPairT a1 b1 :-> TyPairT b2 a2) = do
  Refl <- cmpTy a1 a2
  Refl <- cmpTy b1 b2
  pure $ k1 (\(x, y) -> (y, x))
implSwap _ = Nothing

-- (a -> c) -> (a, b) -> (c, b)
implFirst :: forall t. Ty t -> Maybe t
implFirst ((a1 :-> c1) :-> TyPairT a2 b1 :-> TyPairT c2 b2) = do
  Refl <- cmpTy a1 a2
  Refl <- cmpTy b1 b2
  Refl <- cmpTy c1 c2
  pure $ k1 (\f (x, y) -> (, y) <$> f x)
implFirst _ = Nothing

-- (b -> c) -> (a, b) -> (a, c)
implSecond :: forall t. Ty t -> Maybe t
implSecond ((b1 :-> c1) :-> TyPairT a1 b2 :-> TyPairT a2 c2) = do
  Refl <- cmpTy a1 a2
  Refl <- cmpTy b1 b2
  Refl <- cmpTy c1 c2
  pure $ k1 (\f (x, y) -> (x, ) <$> f y)
implSecond _ = Nothing

-- (a -> c) -> (b -> d) -> (a, b) -> (c, d)
implBimap :: forall t. Ty t -> Maybe t
implBimap ((a1 :-> c1) :-> (b1 :-> d1) :-> TyPairT a2 b2 :-> TyPairT c2 d2) = do
  Refl <- cmpTy a1 a2
  Refl <- cmpTy b1 b2
  Refl <- cmpTy c1 c2
  Refl <- cmpTy d1 d2
  pure $ k2 (\f g (x, y) -> (,) <$> f x <*> g y)
implBimap _ = Nothing

-- (a -> b) -> (a, a) -> (b, b)
implBoth :: forall t. Ty t -> Maybe t
implBoth ((a1 :-> b1) :-> TyPairT a2 a3 :-> TyPairT b2 b3) = do
  Refl <- cmpTy a1 a2
  Refl <- cmpTy a1 a3
  Refl <- cmpTy b1 b2
  Refl <- cmpTy b1 b3
  pure $ k1 (\f (x, y) -> (,) <$> f x <*> f y)
implBoth _ = Nothing

-- (a -> b) -> (a -> c) -> a -> (b, c)
implFanout :: forall t. Ty t -> Maybe t
implFanout ((a1 :-> b1) :-> (a2 :-> c1) :-> a3 :-> TyPairT b2 c2) = do
  Refl <- cmpTy a1 a2
  Refl <- cmpTy a1 a3
  Refl <- cmpTy b1 b2
  Refl <- cmpTy c1 c2
  pure $ k2 (\f g x -> (,) <$> f x <*> g x)
implFanout _ = Nothing

-- [a]
implNil :: forall t. Ty t -> Maybe t
implNil (TyListT _) = Just []
implNil _ = Nothing

-- a -> [a] -> [a]
implCons :: forall t. Ty t -> Maybe t
implCons (a1 :-> TyListT a2 :-> TyListT a3) = do
  Refl <- cmpTy a1 a2
  Refl <- cmpTy a1 a3
  pure (k2 (:))
implCons _ = Nothing

-- [a] -> [b] -> [(a, b)]
implZip :: forall t. Ty t -> Maybe t
implZip (TyListT a1 :-> TyListT b1 :-> TyListT (TyPairT a2 b2)) = do
  Refl <- cmpTy a1 a2
  Refl <- cmpTy b1 b2
  pure (k2 zip)
implZip _ = Nothing

-- [(a, b)] -> ([a], [b])
implUnzip :: forall t. Ty t -> Maybe t
implUnzip (TyListT (TyPairT a1 b1) :-> TyPairT (TyListT a2) (TyListT b2)) = do
  Refl <- cmpTy a1 a2
  Refl <- cmpTy b1 b2
  pure (k1 unzip)
implUnzip _ = Nothing

-- match: store the capture groups of the first match in State, return group 0.
implMatch :: forall t. Ty t -> Maybe t
implMatch ty = do
  Refl <- cmpTy ty matchTy
  pure (\rx -> pure (\s -> do
    let groups = matchGroups rx s
    put (InterpS groups)
    pure (headOr "" groups)))

-- group: read the n-th group recorded by the most recent `match`, ignoring
-- the piped-in value (so it slots into a `|>` pipeline after `match`).
implGroup :: forall t. Ty t -> Maybe t
implGroup ty = do
  Refl <- cmpTy ty groupTy
  pure (\n -> pure (\_ -> readGroup n))

-- Read the n-th group recorded by the most recent `match`, "" if out of range.
readGroup :: Int ~> T.Text
readGroup n = do
  InterpS gs <- get
  pure (if n >= 0 && n < length gs then gs !! n else "")

-- All matched substrings of the first match, empty when pattern doesn't match.
-- 0: the whole match
-- 1.. the matched groups
matchGroups :: Regex -> T.Text -> [T.Text]
matchGroups rx s = case ICUB.find rx s of
  Just m  -> [fromMaybe "" (ICUB.group n m) | n <- [0 .. ICUB.groupCount m]]
  Nothing -> []

-- Replace every match of the regex with the replacement text (taken literally).
-- Empty matches are skipped:
--    - so /x*/ only replaces runs of x.
-- Empty matches are not skipped when:
--    - The pattern is anchored with a leading `^` or trailing `$`.
--      - Matches `sed` behavior - /^/ and /$/ insert at the start or end of every line
--
-- text-icu's `findAll` never finishes when the pattern can match the empty string (e.g. /x*/)
-- so this steps through matches with ICU's `findNext`, which handles them.
--
-- Match offsets are UTF-8 byte offsets, which index `Text` directly.
gsub :: Regex -> T.Text -> T.Text -> T.Text
gsub rx repl txt = unsafePerformIO $ do
  r <- ICUR.regex [ICUB.Multiline] pat
  ICUR.setText r txt
  -- `from` is where the previous match ended (or 0), and `matched` is whether a match ended there.
  let go from matched = do
        found <- ICUR.findNext r
        if not found
          then pure [TU.dropWord8 from txt]
          else do
            s <- fromIntegral <$> ICUR.start_ r 0
            e <- fromIntegral <$> ICUR.end_ r 0
            if s == e && (not lineAnchored || pastLastLine s || (matched && s == from))
              then go from matched
              else (\rest -> slice from s : repl : rest) <$> go e True
  T.concat <$> go 0 False
  where
    pat = ICUB.pattern rx
    lineAnchored = "^" `T.isPrefixOf` pat || endsWithDollar
    -- A trailing `$` that isn't escaped, i.e. preceded by an even number of `\`.
    endsWithDollar = case T.unsnoc pat of
      Just (body, '$') -> even (T.length (T.takeWhileEnd (== '\\') body))
      _                -> False
    -- The empty position after a final newline, which ICU counts as a line.
    pastLastLine pos = pos == TU.lengthWord8 txt && "\n" `T.isSuffixOf` txt
    slice from to = TU.takeWord8 (to - from) (TU.dropWord8 from txt)

headOr :: a -> [a] -> a
headOr def []      = def
headOr _ (x : _) = x
