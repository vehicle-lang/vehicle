-- Tests that unbound variables in the type of a property are reported as
-- unbound, rather than being generalised over (see #676).

property robust:
  type = Vector Bool n
  definition = foreach i . True
