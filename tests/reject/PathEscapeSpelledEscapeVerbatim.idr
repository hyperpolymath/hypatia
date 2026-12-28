-- SPDX-License-Identifier: MPL-2.0
-- A valid name that spells an escape must not be rendered verbatim: it would
-- collide with the name that holds the bad byte.
-- EXPECT: Mismatch between
module PathEscapeSpelledEscapeVerbatim

import Hypatia.ABI.PathEscape

invalid : encode Backslash [Lit Mark, Lit Tag, Lit (Dig (Hi HE)), Lit (Dig (Hi H9))]
            = [Mark, Tag, Dig (Hi HE), Dig (Hi H9)]
invalid = Refl
