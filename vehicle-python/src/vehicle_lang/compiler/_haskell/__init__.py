"""
The data types that the Haskell implementation outputs as JSON, with a module for
each kind of output.

Every class here mirrors a Haskell type and is annotated with `@haskell` (see
`decode`), apart from the base class `AST` in `program`. Conversely, every class
annotated with `@haskell` is here, apart from `VehicleUserError`, which is with the
other errors in `vehicle_lang.compiler.error`.
"""
