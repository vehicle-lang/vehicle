network net:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

parameter epsilon:
  type = Real

parameter factor:
  type = Real

-- Test that domains formed by operations over purely constant terms
-- extract without errors. E.g. epsilon * factor instead of just epsilon.
-- Regression test for unlinearisable VMulRatTensor/VDivRatTensor when pure constants.
property boundedByEpsilonFactor:
  type = Bool
  definition = forall x . (-epsilon * factor) < x ! 0 < (epsilon * factor) => (-(epsilon / factor)) < net x ! 0 < (epsilon / factor)
