import StandardLibrary.Core
import StandardLibrary.Quantifiers

-- Encodings of the elements of a finite type `t` as tensors of reals, for
-- example to give the inputs of a network that are not reals, via the `encoding`
-- option of the inputs of a `network`.

-- The one-hot encoding, i.e. the vector that is `1` at the index of the
-- element and `0` everywhere else.
oneHot : {t : Type} -> {n : Nat} -> {{IsFinite t n}} -> t -> Tensor Real [n]
oneHot x = foreach i . if i == toIndex x then 1 else 0

-- The ordinal encoding, i.e. the index of the element as a real. It is
-- calculated by counting the indices that are smaller than the element's, as
-- there is no conversion from indices to reals.
ordinal : {t : Type} -> {n : Nat} -> {{IsFinite t n}} -> t -> Real
ordinal {t} {n} x = reduceAdd (typeAnn (Tensor Real [n]) (foreach i . if i < toIndex x then 1 else 0))
