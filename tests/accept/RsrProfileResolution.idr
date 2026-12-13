-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
--
-- POSITIVE CONTROL (RSR capability-profile resolution).  The cases of
-- test/rules/rsr_conformance_test.exs that exercise the profile reader,
-- stated against the model in src/Hypatia/ABI/RsrProfile.idr and accepted
-- by evaluation, plus the module's theorems applied to them.
-- scripts/check-verdicts.sh requires Idris2 to ACCEPT this module; the
-- RSR-profile cases in tests/reject/ are the other half.
--
-- A2ML is fully retired (13/12/2026): the chora deed's top-level
-- (rsr-profile …) clause is the only carrier, so there is no legacy
-- state to construct here at all.

module RsrProfileResolution

import Hypatia.ABI.RsrProfile

%default total
%unbound_implicits off

-- `(rsr-profile :version "1.0.0" :capabilities ("container" rust))`, after the
-- deed's own top-level fields.
deedEra : List TopItem
deedEra =
  [ OtherTopField, OtherTopField
  , ProfileClause [ BodyField KOther ScalarValue
                  , BodyField KCapabilities (ListValue [StrAtom "container", SymAtom "rust"]) ]
  ]

-- Strings and symbols alike, in order.
deedEraDeclares : declaredCapabilities (MkProfileSource (Just RsrProfileResolution.deedEra))
                  = CapsList ["container", "rust"]
deedEraDeclares = Refl

bashBody : List BodyItem
bashBody = [BodyField KOther ScalarValue, BodyField KCapabilities (ListValue [StrAtom "bash"])]

bashDeed : List TopItem
bashDeed = [OtherTopField, ProfileClause RsrProfileResolution.bashBody]

deedDecidesHere : declaredCapabilities (MkProfileSource (Just RsrProfileResolution.bashDeed))
           = CapsList ["bash"]
deedDecidesHere = deedDecides bashDeed bashBody Refl [StrAtom "bash"] [] Refl

-- Two clauses declare nothing.
dupDeed : List TopItem
dupDeed =
  [ ProfileClause [BodyField KCapabilities (ListValue [StrAtom "bash"])]
  , ProfileClause [BodyField KCapabilities (ListValue [StrAtom "rust"])]
  ]

dupDeclaresNothing : declaredCapabilities (MkProfileSource (Just RsrProfileResolution.dupDeed))
                     = CapsNone
dupDeclaresNothing = duplicateDeclaresNothing dupDeed Refl

dupFails : criterion322 (MkProfileSource (Just RsrProfileResolution.dupDeed)) = Fail
dupFails = duplicateFailsCriterion dupDeed Refl

-- `(rsr-profile :version "1.0.0")`: one clause, no list.
listlessBody : List BodyItem
listlessBody = [BodyField KOther ScalarValue]

listlessDeed : List TopItem
listlessDeed = [ProfileClause RsrProfileResolution.listlessBody]

listlessNothing : declaredCapabilities (MkProfileSource (Just RsrProfileResolution.listlessDeed))
                  = CapsNone
listlessNothing = listlessDeclaresNothing listlessDeed listlessBody Refl Refl

listlessFails : criterion322 (MkProfileSource (Just RsrProfileResolution.listlessDeed)) = Fail
listlessFails = listlessFailsCriterion listlessDeed listlessBody Refl Refl

-- A capabilities field that is not a list is skipped; a later list is read.
scalarThenList : declaredCapabilities
                   (MkProfileSource
                     (Just [ProfileClause [ BodyField KCapabilities ScalarValue
                                          , BodyField KCapabilities (ListValue [StrAtom "a"]) ]]))
                 = CapsList ["a"]
scalarThenList = Refl

-- An empty list is a declared (empty) profile, not `:none`.
emptyListDeclared : scorecardProfilePresent
                      (declaredCapabilities
                        (MkProfileSource (Just [ProfileClause [BodyField KCapabilities (ListValue [])]])))
                    = True
emptyListDeclared = Refl

-- `(notes (rsr-profile :capabilities ("container")))`: a nested clause is not
-- the profile, and there is no fallback carrier.
nestedDeed : List TopItem
nestedDeed = [OtherTopField, OtherClause]

nestedDeclaresNothing : declaredCapabilities (MkProfileSource (Just RsrProfileResolution.nestedDeed))
                  = CapsNone
nestedDeclaresNothing = noClauseDeclaresNothing nestedDeed Refl

-- Empty repo: no deed; 3.2.2 fails and no profile is present.
emptyRepoFails : criterion322 (MkProfileSource Nothing) = Fail
emptyRepoFails = noDeedFails

emptyRepoNotPresent : scorecardProfilePresent (declaredCapabilities (MkProfileSource Nothing))
                      = False
emptyRepoNotPresent = Refl

emptyRepoAgrees : passes (criterion322 (MkProfileSource Nothing))
                  = scorecardProfilePresent (declaredCapabilities (MkProfileSource Nothing))
emptyRepoAgrees = profilePresentAgrees (MkProfileSource Nothing)
