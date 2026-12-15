-- Tests that unbound variables in the type of a property are reported as
-- unbound, rather than being generalised over (see #676).

@property
robust : Vector Bool n
robust = foreach i . True
