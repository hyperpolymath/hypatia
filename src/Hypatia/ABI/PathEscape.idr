-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
--
||| The file-name escaping of lib/hypatia/path_escape.ex is injective: two
||| different names never render the same (`encodeInjective`), for both the
||| `\xHH` form (json, text, github) and the `%HH` form (SARIF).
|||
||| This is a model, not the Elixir code. test/path_escape_test.exs checks the
||| code over every short name in the same alphabet.
module Hypatia.ABI.PathEscape

%default total

||| Hex digits, split so that a byte that is not UTF-8 (always 0x80 or above)
||| has a first digit that no escaped literal (`%25`, `%5C`) can have.
public export
data Low = L0 | L1 | L2 | L3 | L4 | L5 | L6 | L7

public export
data High = H8 | H9 | HA | HB | HC | HD | HE | HF

public export
data Digit = Lo Low | Hi High

||| One character of a name, as far as escaping can tell characters apart.
public export
data Sym
  = Mark       -- the escape character: `\` or `%`
  | Tag        -- the `x` of `\xHH`
  | Sep        -- a literal backslash, in the `%HH` form
  | Dig Digit  -- an upper-case hex digit
  | Chr Nat    -- any other character both forms keep
  | Res Nat    -- an ASCII character, not `%` or `\`, that the `%HH` form encodes
  | Code Nat   -- the two hex digits of `Res n`; being ASCII and neither `%`
               -- nor `\`, they differ from `25`, `5C` and any bad byte's

||| A name is a list of characters and of bytes that are not UTF-8.
public export
data Atom = Lit Sym | Bad High Digit

public export
data Style = Backslash | Percent

public export
escAtom : Style -> Atom -> List Sym
escAtom Backslash (Lit Mark)    = [Mark, Mark]
escAtom Backslash (Lit Tag)     = [Tag]
escAtom Backslash (Lit Sep)     = [Sep]
escAtom Backslash (Lit (Dig d)) = [Dig d]
escAtom Backslash (Lit (Chr n)) = [Chr n]
escAtom Backslash (Lit (Res n)) = [Res n]
escAtom Backslash (Lit (Code n)) = [Code n]
escAtom Backslash (Bad h l)     = [Mark, Tag, Dig (Hi h), Dig l]
escAtom Percent (Lit Mark)      = [Mark, Dig (Lo L2), Dig (Lo L5)]
escAtom Percent (Lit Tag)       = [Tag]
escAtom Percent (Lit Sep)       = [Mark, Dig (Lo L5), Dig (Hi HC)]
escAtom Percent (Lit (Dig d))   = [Dig d]
escAtom Percent (Lit (Chr n))   = [Chr n]
escAtom Percent (Lit (Res n))   = [Mark, Code n]
escAtom Percent (Lit (Code n))  = [Code n]
escAtom Percent (Bad h l)       = [Mark, Dig (Hi h), Dig l]

public export
esc : Style -> List Atom -> List Sym
esc s [] = []
esc s (a :: as) = escAtom s a ++ esc s as

public export
dec : Style -> List Sym -> Maybe (List Atom)
dec s [] = Just []
dec Backslash (Mark :: Mark :: r) = map (Lit Mark ::) (dec Backslash r)
dec Backslash (Mark :: Tag :: Dig (Hi h) :: Dig l :: r) =
  map (Bad h l ::) (dec Backslash r)
dec Backslash (Mark :: _) = Nothing
dec Backslash (x :: r) = map (Lit x ::) (dec Backslash r)
dec Percent (Mark :: Dig (Lo L2) :: Dig (Lo L5) :: r) =
  map (Lit Mark ::) (dec Percent r)
dec Percent (Mark :: Dig (Lo L5) :: Dig (Hi HC) :: r) =
  map (Lit Sep ::) (dec Percent r)
dec Percent (Mark :: Dig (Hi h) :: Dig l :: r) = map (Bad h l ::) (dec Percent r)
dec Percent (Mark :: Code n :: r) = map (Lit (Res n) ::) (dec Percent r)
dec Percent (Mark :: _) = Nothing
dec Percent (x :: r) = map (Lit x ::) (dec Percent r)

decEsc : (s : Style) -> (as : List Atom) -> dec s (esc s as) = Just as
decEsc Backslash [] = Refl
decEsc Percent [] = Refl
decEsc Backslash (Lit Mark :: as)    = rewrite decEsc Backslash as in Refl
decEsc Backslash (Lit Tag :: as)     = rewrite decEsc Backslash as in Refl
decEsc Backslash (Lit Sep :: as)     = rewrite decEsc Backslash as in Refl
decEsc Backslash (Lit (Dig d) :: as) = rewrite decEsc Backslash as in Refl
decEsc Backslash (Lit (Chr n) :: as) = rewrite decEsc Backslash as in Refl
decEsc Backslash (Lit (Res n) :: as)    = rewrite decEsc Backslash as in Refl
decEsc Backslash (Lit (Code n) :: as)   = rewrite decEsc Backslash as in Refl
decEsc Backslash (Bad h l :: as)     = rewrite decEsc Backslash as in Refl
decEsc Percent (Lit Mark :: as)      = rewrite decEsc Percent as in Refl
decEsc Percent (Lit Tag :: as)       = rewrite decEsc Percent as in Refl
decEsc Percent (Lit Sep :: as)       = rewrite decEsc Percent as in Refl
decEsc Percent (Lit (Dig d) :: as)   = rewrite decEsc Percent as in Refl
decEsc Percent (Lit (Chr n) :: as)   = rewrite decEsc Percent as in Refl
decEsc Percent (Lit (Res n) :: as)     = rewrite decEsc Percent as in Refl
decEsc Percent (Lit (Code n) :: as)    = rewrite decEsc Percent as in Refl
decEsc Percent (Bad h l :: as)       = rewrite decEsc Percent as in Refl

unjust : Just x = Just y -> x = y
unjust Refl = Refl

escInjective : (s : Style) -> (a, b : List Atom) -> esc s a = esc s b -> a = b
escInjective s a b same =
  unjust (trans (sym (decEsc s a)) (trans (cong (dec s) same) (decEsc s b)))

||| The text begins with something that reads as an escape.
public export
data Starts : Style -> List Sym -> Type where
  BackslashStart : Starts Backslash (Mark :: Tag :: Dig a :: Dig b :: r)
  PercentStart : Starts Percent (Mark :: Dig a :: Dig b :: r)

public export
data Has : Style -> List Sym -> Type where
  Here : Starts s t -> Has s t
  There : Has s t -> Has s (x :: t)

public export
starts : (s : Style) -> (t : List Sym) -> Maybe (Starts s t)
starts Backslash (Mark :: Tag :: Dig _ :: Dig _ :: _) = Just BackslashStart
starts Percent (Mark :: Dig _ :: Dig _ :: _) = Just PercentStart
starts _ _ = Nothing

public export
find : (s : Style) -> (t : List Sym) -> Maybe (Has s t)
find s [] = map Here (starts s [])
find s (x :: xs) =
  case starts s (x :: xs) of
    Just here => Just (Here here)
    Nothing => map There (find s xs)

||| A name's characters, when every one of its bytes is UTF-8.
public export
plain : List Atom -> Maybe (List Sym)
plain [] = Just []
plain (Lit x :: as) = map (x ::) (plain as)
plain (Bad _ _ :: _) = Nothing

||| `Hypatia.PathEscape.path/1` and `uri/1`: a name is left as it is unless it
||| holds a bad byte or already reads as escaped.
public export
encode : Style -> List Atom -> List Sym
encode s as =
  case plain as of
    Nothing => esc s as
    Just t => case find s t of
      Just _ => esc s as
      Nothing => t

lits : List Sym -> List Atom
lits [] = []
lits (x :: xs) = Lit x :: lits xs

plainLits : (as : List Atom) -> (t : List Sym) -> plain as = Just t -> as = lits t
plainLits [] t eq = rewrite sym (unjust eq) in Refl
plainLits (Lit x :: as) t eq with (plain as) proof p
  plainLits (Lit x :: as) t eq | Just u =
    rewrite sym (unjust eq) in cong (Lit x ::) (plainLits as u p)
  plainLits (Lit x :: as) t eq | Nothing = absurd eq
plainLits (Bad _ _ :: _) _ eq = absurd eq

||| Escaping one more character in front keeps the rest readable as escaped.
skip : (s : Style) -> (a : Atom) -> Has s r -> Has s (escAtom s a ++ r)
skip Backslash (Lit Mark) h    = There (There h)
skip Backslash (Lit Tag) h     = There h
skip Backslash (Lit Sep) h     = There h
skip Backslash (Lit (Dig _)) h = There h
skip Backslash (Lit (Chr _)) h = There h
skip Backslash (Lit (Res _)) h = There h
skip Backslash (Lit (Code _)) h = There h
skip Backslash (Bad _ _) h     = There (There (There (There h)))
skip Percent (Lit Mark) h      = There (There (There h))
skip Percent (Lit Tag) h       = There h
skip Percent (Lit Sep) h       = There (There (There h))
skip Percent (Lit (Dig _)) h   = There h
skip Percent (Lit (Chr _)) h   = There h
skip Percent (Lit (Res _)) h   = There (There h)
skip Percent (Lit (Code _)) h  = There h
skip Percent (Bad _ _) h       = There (There (There h))

mapNothing : (m : Maybe t) -> map f m = Nothing -> m = Nothing
mapNothing Nothing _ = Refl
mapNothing (Just _) eq = absurd eq

badStart : (s : Style) -> Has s (escAtom s (Bad h l) ++ r)
badStart Backslash = Here BackslashStart
badStart Percent = Here PercentStart

badHas : (s : Style) -> (as : List Atom) -> plain as = Nothing -> Has s (esc s as)
badHas s [] eq = absurd eq
badHas s (Bad _ _ :: _) _ = badStart s
badHas s (Lit x :: as) eq =
  skip s (Lit x) (badHas s as (mapNothing (plain as) eq))

Uninhabited (Starts s []) where
  uninhabited BackslashStart impossible
  uninhabited PercentStart impossible

startHas : Starts s t -> Has s (esc s (lits t))
startHas BackslashStart = There (Here BackslashStart)
startHas PercentStart = Here PercentStart

patternHas : (s : Style) -> (t : List Sym) -> Has s t -> Has s (esc s (lits t))
patternHas _ _ (Here p) = startHas p
patternHas s (x :: xs) (There h) = skip s (Lit x) (patternHas s xs h)

startsFound : Starts s t -> starts s t = Nothing -> Void
startsFound BackslashStart eq = absurd eq
startsFound PercentStart eq = absurd eq

found : (s : Style) -> (t : List Sym) -> Has s t -> find s t = Nothing -> Void
found s [] (Here p) _ = absurd p
found s (x :: xs) h eq with (starts s (x :: xs)) proof p
  found s (x :: xs) h eq | Just _ = absurd eq
  found s (x :: xs) (Here q) eq | Nothing = startsFound q p
  found s (x :: xs) (There h) eq | Nothing =
    found s xs h (mapNothing (find s xs) eq)

||| Every rendering is one of two kinds, and the output says which.
data Rendered : Style -> List Atom -> List Sym -> Type where
  Escaped : out = esc s as -> Has s out -> Rendered s as out
  Verbatim : as = lits out -> (Has s out -> Void) -> Rendered s as out

view : (s : Style) -> (as : List Atom) -> Rendered s as (encode s as)
view s as with (plain as) proof p
  view s as | Nothing = Escaped Refl (badHas s as p)
  view s as | Just t with (find s t) proof q
    view s as | Just t | Just h =
      Escaped Refl
        (rewrite plainLits as t p in patternHas s t h)
    view s as | Just t | Nothing =
      Verbatim (plainLits as t p) (\h => found s t h q)

apart : (s : Style) -> x = y -> Has s x -> (Has s y -> Void) -> Void
apart s Refl has hasNot = hasNot has

||| Two names that render the same are the same name.
export
encodeInjective : (s : Style) -> (a, b : List Atom) ->
                  encode s a = encode s b -> a = b
encodeInjective s a b same with (view s a) | (view s b)
  _ | Escaped ea _ | Escaped eb _ =
    escInjective s a b (trans (sym ea) (trans same eb))
  _ | Escaped _ has | Verbatim _ hasNot = void (apart s same has hasNot)
  _ | Verbatim _ hasNot | Escaped _ has = void (apart s (sym same) has hasNot)
  _ | Verbatim va _ | Verbatim vb _ =
    trans va (trans (cong lits same) (sym vb))
