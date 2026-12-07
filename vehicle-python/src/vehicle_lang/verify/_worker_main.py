"""
The entry point of the worker process that runs the solver, kept separate from
`vehicle_lang.verify._worker` as that is imported by `vehicle_lang.verify`.
"""

from ._worker import main

if __name__ == "__main__":
    main()
