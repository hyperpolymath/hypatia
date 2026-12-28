-- SPDX-License-Identifier: MPL-2.0
-- Positive control: bad<E9> and the valid name that spells its escape render
-- differently, and an ordinary name is unchanged.
module PathEscapeRenderings

import Hypatia.ABI.PathEscape

badByte : encode Backslash [Bad HE (Hi H9)]
            = [Mark, Tag, Dig (Hi HE), Dig (Hi H9)]
badByte = Refl

spelled : encode Backslash [Lit Mark, Lit Tag, Lit (Dig (Hi HE)), Lit (Dig (Hi H9))]
            = [Mark, Mark, Tag, Dig (Hi HE), Dig (Hi H9)]
spelled = Refl

ordinary : encode Percent [Lit (Chr 97), Lit Mark, Lit (Chr 98)]
             = [Chr 97, Mark, Chr 98]
ordinary = Refl

-- `a#<E9>`: the `#` is encoded, so it stays in the URI path.
delimiter : encode Percent [Lit (Chr 97), Lit (Res 35), Bad HE (Hi H9)]
              = [Chr 97, Mark, Code 35, Mark, Dig (Hi HE), Dig (Hi H9)]
delimiter = Refl
