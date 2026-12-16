-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
--
-- Hypatia ABI — Decision evidence graph, constraint propagation (E0-07).
--
-- Withdrawal reasons are a hybrid lattice: a set of atomic grounds
-- (powerset lattice) at a scope (row < outcomeSet < recipe < fleet),
-- ordered componentwise.  Nodes (decisions, findings, outcome rows,
-- recipes) rest on other nodes along edges; a withdrawal propagates
-- along reverse rests-on edges by joining, iterated to the least fixed
-- point.  lib/withdrawal_reason.ex and lib/decision_evidence_graph.ex
-- are the runtime mirrors; node ids are abstracted to Nat here (the
-- runtime names them by string), and provenance, timestamps and the
-- live store are runtime-only and not modelled.
--
-- What is proved here (Idris2, %default total, no proof-bypass
-- primitives):
--   * `joinIdempotent`, `joinCommutative`: join is a semilattice join;
--   * `joinUpperBound`: an element is below its join with any other
--     (monotonicity of one update: joining never weakens).
-- What is stated and fixture-checked, not proved in general:
--   * transfer monotonicity, step monotonicity, fixed-point
--     soundness and leastness, and termination by finite height
--     (heightBound names the bound; `propagate` is fuelled by it).
--     The Elixir mirror property-tests those over the finite lattice
--     (exhaustive laws, confluence over edge permutations, leastness
--     against brute-force enumeration); the general Idris proofs are
--     the remaining obligation, recorded in the proof ledger and not
--     claimed here.
-- The correspondence with the runtime is ASSUMED, not checked.

module Hypatia.ABI.DecisionEvidenceGraph

import public Data.So

%default total

------------------------------------------------------------------------
-- Section 1: Grounds, scope, element (the hybrid lattice)
------------------------------------------------------------------------

||| The closed set of atomic grounds.  There is no constructor for any
||| other ground, so a non-lattice reason cannot be named here; the
||| runtime refuses it at parse.
public export
data Ground
  = RecordedInError
  | VerificationInvalid
  | Duplicate
  | Superseded

||| What a withdrawal reaches, least to greatest.
public export
data Scope = RowScope | OutcomeSetScope | RecipeScope | FleetScope

||| A set of atomic grounds, as one Bool per atom (the powerset).
public export
record Grounds where
  constructor MkGrounds
  recordedInError     : Bool
  verificationInvalid : Bool
  duplicate           : Bool
  superseded          : Bool

||| A lattice element: grounds at a scope.
public export
record Element where
  constructor MkElement
  grounds : Grounds
  scope   : Scope

public export
bottomGrounds : Grounds
bottomGrounds = MkGrounds False False False False

public export
topGrounds : Grounds
topGrounds = MkGrounds True True True True

public export
bottom : Element
bottom = MkElement bottomGrounds RowScope

public export
top : Element
top = MkElement topGrounds FleetScope

public export
scopeRank : Scope -> Nat
scopeRank RowScope        = 0
scopeRank OutcomeSetScope = 1
scopeRank RecipeScope     = 2
scopeRank FleetScope      = 3

-- Strict boolean operations: the Prelude `||`/`&&` are lazy
-- (Delay), which blocks the join-law proofs below from reducing.
public export
orBool : Bool -> Bool -> Bool
orBool True  _ = True
orBool False y = y

public export
andBool : Bool -> Bool -> Bool
andBool True  y = y
andBool False _ = False

public export
leqNat : Nat -> Nat -> Bool
leqNat Z     _     = True
leqNat (S _) Z     = False
leqNat (S m) (S n) = leqNat m n

public export
joinScope : Scope -> Scope -> Scope
joinScope RowScope        b               = b
joinScope OutcomeSetScope RowScope        = OutcomeSetScope
joinScope OutcomeSetScope b               = b
joinScope RecipeScope     FleetScope      = FleetScope
joinScope RecipeScope     _               = RecipeScope
joinScope FleetScope      _               = FleetScope

public export
meetScope : Scope -> Scope -> Scope
meetScope RowScope        _               = RowScope
meetScope OutcomeSetScope RowScope        = RowScope
meetScope OutcomeSetScope _               = OutcomeSetScope
meetScope RecipeScope     FleetScope      = RecipeScope
meetScope RecipeScope     b               = b
meetScope FleetScope      b               = b

public export
joinGrounds : Grounds -> Grounds -> Grounds
joinGrounds (MkGrounds a b c d) (MkGrounds e f g h) =
  MkGrounds (orBool a e) (orBool b f) (orBool c g) (orBool d h)

public export
meetGrounds : Grounds -> Grounds -> Grounds
meetGrounds (MkGrounds a b c d) (MkGrounds e f g h) =
  MkGrounds (andBool a e) (andBool b f) (andBool c g) (andBool d h)

public export
joinElement : Element -> Element -> Element
joinElement (MkElement g s) (MkElement g' s') =
  MkElement (joinGrounds g g') (joinScope s s')

public export
meetElement : Element -> Element -> Element
meetElement (MkElement g s) (MkElement g' s') =
  MkElement (meetGrounds g g') (meetScope s s')

||| Grounds implication, one atom: present in the first only if
||| present in the second.
public export
implies : Bool -> Bool -> Bool
implies x y = orBool (not x) y

public export
leqBool : Element -> Element -> Bool
leqBool (MkElement (MkGrounds a b c d) s) (MkElement (MkGrounds e f g h) s') =
  andBool (andBool (andBool (andBool (implies a e) (implies b f))
                            (implies c g))
                   (implies d h))
          (leqNat (scopeRank s) (scopeRank s'))

public export
isBottom : Element -> Bool
isBottom (MkElement (MkGrounds a b c d) _) =
  not (orBool a (orBool b (orBool c d)))

------------------------------------------------------------------------
-- Section 2: Join laws (proved)
------------------------------------------------------------------------

orIdem : (x : Bool) -> orBool x x = x
orIdem False = Refl
orIdem True  = Refl

orComm : (x, y : Bool) -> orBool x y = orBool y x
orComm False False = Refl
orComm False True  = Refl
orComm True  False = Refl
orComm True  True  = Refl

joinGroundsIdem : (g : Grounds) -> joinGrounds g g = g
joinGroundsIdem (MkGrounds a b c d) =
  rewrite orIdem a in rewrite orIdem b in
  rewrite orIdem c in rewrite orIdem d in Refl

joinGroundsComm : (g, h : Grounds) -> joinGrounds g h = joinGrounds h g
joinGroundsComm (MkGrounds a b c d) (MkGrounds e f g h) =
  rewrite orComm a e in rewrite orComm b f in
  rewrite orComm c g in rewrite orComm d h in Refl

joinScopeIdem : (s : Scope) -> joinScope s s = s
joinScopeIdem RowScope        = Refl
joinScopeIdem OutcomeSetScope = Refl
joinScopeIdem RecipeScope     = Refl
joinScopeIdem FleetScope      = Refl

joinScopeComm : (s, t : Scope) -> joinScope s t = joinScope t s
joinScopeComm RowScope        RowScope        = Refl
joinScopeComm RowScope        OutcomeSetScope = Refl
joinScopeComm RowScope        RecipeScope     = Refl
joinScopeComm RowScope        FleetScope      = Refl
joinScopeComm OutcomeSetScope RowScope        = Refl
joinScopeComm OutcomeSetScope OutcomeSetScope = Refl
joinScopeComm OutcomeSetScope RecipeScope     = Refl
joinScopeComm OutcomeSetScope FleetScope      = Refl
joinScopeComm RecipeScope     RowScope        = Refl
joinScopeComm RecipeScope     OutcomeSetScope = Refl
joinScopeComm RecipeScope     RecipeScope     = Refl
joinScopeComm RecipeScope     FleetScope      = Refl
joinScopeComm FleetScope      RowScope        = Refl
joinScopeComm FleetScope      OutcomeSetScope = Refl
joinScopeComm FleetScope      RecipeScope     = Refl
joinScopeComm FleetScope      FleetScope      = Refl

||| Join is idempotent: withdrawing twice for the same reason is
||| withdrawing once.
public export
joinIdempotent : (e : Element) -> joinElement e e = e
joinIdempotent (MkElement g s) =
  rewrite joinGroundsIdem g in rewrite joinScopeIdem s in Refl

||| Join is commutative: the order reasons arrive in does not matter.
public export
joinCommutative : (e, f : Element) -> joinElement e f = joinElement f e
joinCommutative (MkElement g s) (MkElement g' s') =
  rewrite joinGroundsComm g g' in rewrite joinScopeComm s s' in Refl

soAnd : So x -> So y -> So (andBool x y)
soAnd Oh Oh = Oh

impliesJoin : (x, y : Bool) -> So (implies x (orBool x y))
impliesJoin False _     = Oh
impliesJoin True  False = Oh
impliesJoin True  True  = Oh

scopeLeqJoin : (s, t : Scope) -> So (leqNat (scopeRank s) (scopeRank (joinScope s t)))
scopeLeqJoin RowScope        _               = Oh
scopeLeqJoin OutcomeSetScope RowScope        = Oh
scopeLeqJoin OutcomeSetScope OutcomeSetScope = Oh
scopeLeqJoin OutcomeSetScope RecipeScope     = Oh
scopeLeqJoin OutcomeSetScope FleetScope      = Oh
scopeLeqJoin RecipeScope     RowScope        = Oh
scopeLeqJoin RecipeScope     OutcomeSetScope = Oh
scopeLeqJoin RecipeScope     RecipeScope     = Oh
scopeLeqJoin RecipeScope     FleetScope      = Oh
scopeLeqJoin FleetScope      RowScope        = Oh
scopeLeqJoin FleetScope      OutcomeSetScope = Oh
scopeLeqJoin FleetScope      RecipeScope     = Oh
scopeLeqJoin FleetScope      FleetScope      = Oh

||| Monotonicity of one update: an element is below its join with
||| any other.  Joining a new reason can never weaken a withdrawal;
||| there is no un-join.
public export
joinUpperBound : (e, f : Element) -> So (leqBool e (joinElement e f))
joinUpperBound (MkElement (MkGrounds a b c d) s)
               (MkElement (MkGrounds e f g h) s') =
  soAnd (soAnd (soAnd (soAnd (impliesJoin a e) (impliesJoin b f))
                      (impliesJoin c g))
               (impliesJoin d h))
        (scopeLeqJoin s s')

------------------------------------------------------------------------
-- Section 3: The graph and propagation
------------------------------------------------------------------------

public export
data NodeKind = DecisionNode | FindingNode | OutcomeRowNode | RecipeNode

||| E0-32 claim: `AnyClaim` survives through one intact support;
||| `ThresholdClaim` is a hyperedge and falls when any cited support
||| is withdrawn.
public export
data Claim = AnyClaim | ThresholdClaim

public export
record Node where
  constructor MkNode
  nodeId : Nat
  kind   : NodeKind
  claim  : Claim
  state  : Element

||| `fromNode` rests on `toNode`; the constraint propagated along the edge is
||| the support state with scope widened to at least `transferScope`.
public export
record Edge where
  constructor MkEdge
  fromNode      : Nat
  toNode        : Nat
  transferScope : Scope

public export
record Graph where
  constructor MkGraph
  nodes : List Node
  edges : List Edge

||| The constraint an edge propagates.  Bottom (intact support)
||| propagates nothing.
public export
transfer : Element -> Scope -> Element
transfer e widen =
  if isBottom e
    then bottom
    else MkElement (grounds e) (joinScope (scope e) widen)

public export
allBool : (a -> Bool) -> List a -> Bool
allBool _ []        = True
allBool f (x :: xs) = andBool (f x) (allBool f xs)

public export
anyBool : (a -> Bool) -> List a -> Bool
anyBool _ []        = False
anyBool f (x :: xs) = orBool (f x) (anyBool f xs)

public export
eqNat : Nat -> Nat -> Bool
eqNat Z     Z     = True
eqNat Z     (S _) = False
eqNat (S _) Z     = False
eqNat (S m) (S n) = eqNat m n

public export
lookupState : Nat -> List Node -> Element
lookupState _ [] = bottom
lookupState i (n :: ns) =
  if eqNat (nodeId n) i then state n else lookupState i ns

-- Explicit recursion rather than list comprehensions: the
-- comprehension monad's Delay blocks reduction in fixtures.
public export
supportTransfers : Graph -> Nat -> List Edge -> List Element
supportTransfers _     _  []          = []
supportTransfers graph id (edge :: es) =
  if eqNat (fromNode edge) id
    then transfer (lookupState (toNode edge) (nodes graph))
                  (transferScope edge)
         :: supportTransfers graph id es
    else supportTransfers graph id es

public export
stepNodes : Graph -> List Node -> List Node
stepNodes _     []       = []
stepNodes graph (n :: ns) =
  MkNode (nodeId n) (kind n) (claim n)
         (foldl joinElement (state n)
                (supportTransfers graph (nodeId n) (edges graph)))
  :: stepNodes graph ns

||| One propagation round for one node: join the transfer of every
||| support it rests on into its state.  The update only joins, so
||| by `joinUpperBound` a round never weakens any node.
public export
stepNode : Graph -> Node -> Element
stepNode graph node =
  foldl joinElement (state node)
    (supportTransfers graph (nodeId node) (edges graph))

public export
step : Graph -> Graph
step graph = MkGraph (stepNodes graph (nodes graph)) (edges graph)

||| Height of the product lattice: 4 atoms can be added one at a
||| time and scope can rise 3 times.
public export
latticeHeight : Nat
latticeHeight = 7

||| Kleene bound: each round reaches the fixed point or strictly
||| raises some node, so this many rounds always suffice.  The
||| termination proof by finite height is a stated obligation (see
||| the header); `propagate` is fuelled by the bound so it is total
||| regardless.
public export
heightBound : Graph -> Nat
heightBound graph = length (nodes graph) * latticeHeight + 1

public export
propagate : Nat -> Graph -> Graph
propagate Z     graph = graph
propagate (S k) graph = propagate k (step graph)

||| Soundness receipt, checkable: every edge constraint is
||| satisfied (`state[from] >= transfer(state[to])`).
public export
soundBool : Graph -> Bool
soundBool graph =
  allBool (\edge => leqBool (transfer (lookupState (toNode edge) (nodes graph))
                                  (transferScope edge))
                        (lookupState (fromNode edge) (nodes graph)))
      (edges graph)

||| Survival by claim, at the graph's current states.  A node's own
||| non-bottom grounds withdraw it whatever its claim; otherwise
||| `AnyClaim` needs one support transferring bottom and
||| `ThresholdClaim` needs every support to.
public export
survivesBool : Graph -> Node -> Bool
survivesBool graph node =
  if not (isBottom (state node))
    then False
    else
      let support = supportTransfers graph (nodeId node) (edges graph)
      in case support of
           [] => True
           _  => case claim node of
                   AnyClaim       => anyBool isBottom support
                   ThresholdClaim => allBool isBottom support

||| The echo type over a point: the fibre with witnesses.  An
||| element is the specific `a` together with the proof it lands
||| on `b`; losing the witness loses which evidence supported the
||| claim.  Kategoria is the topological family map: nodes sit in
||| families (kinds), maps between families must state their fibre
||| behaviour.
public export
Echo : {a, b : Type} -> (f : a -> b) -> b -> Type
Echo f y = (x : a ** f x = y)

||| The rests-on map of a graph, as a function from edges to the
||| node rested on.  The fibre over a node is the echo of this map:
||| every edge resting on it, with its witness.
public export
restsOn : Graph -> Edge -> Nat
restsOn _ edge = toNode edge

||| Witness ids of the fibre over a node: the nodes resting
||| directly on it.
public export
fibreWitnessesOf : Nat -> List Edge -> List Nat
fibreWitnessesOf _      []          = []
fibreWitnessesOf target (edge :: es) =
  if eqNat (toNode edge) target
    then fromNode edge :: fibreWitnessesOf target es
    else fibreWitnessesOf target es

public export
fibreWitnesses : Graph -> Nat -> List Nat
fibreWitnesses graph target = fibreWitnessesOf target (edges graph)

||| A correction from one graph to another preserves fibres when
||| every node's witness list is unchanged.  Dropping, merging or
||| splitting a witness makes this `False`; such a change is only
||| legitimate when explicit and recorded (runtime audit log), and
||| a correction claiming preservation while dropping a witness
||| must not typecheck (see the reject fixture).
public export
eqListNat : List Nat -> List Nat -> Bool
eqListNat []        []        = True
eqListNat []        (_ :: _)  = False
eqListNat (_ :: _)  []        = False
eqListNat (x :: xs) (y :: ys) = andBool (eqNat x y) (eqListNat xs ys)

public export
fibrePreserved : Graph -> Graph -> Bool
fibrePreserved before after = preserved (nodes before)
  where
    preserved : List Node -> Bool
    preserved []        = True
    preserved (n :: ns) =
      andBool (eqListNat (fibreWitnesses before (nodeId n))
                         (fibreWitnesses after (nodeId n)))
              (preserved ns)

-- Obligation (stated, not proved here): `transfer`, the
-- propagation step and any retype are fibre-preserving maps on
-- echoes — witnesses travel with the joined state and are never
-- discarded.  The runtime checks witness sets before/after every
-- typing correction and refuses unrecorded fibre loss; the
-- general proof over all graphs is a stated remainder, not
-- claimed as proven.
