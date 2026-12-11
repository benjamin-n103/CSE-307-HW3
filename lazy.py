"""CSE 307 -- Assignment III, Part 3: Lazy Objects in Python

Name: Benjamin Ng
SBU ID: 116146294

Replace every stub with a working implementation. You may add helper
methods and attributes, but do NOT rename, remove, or change the signature
of anything declared here.

Run (Python 3.10+, standard library only):  python3 lazy.py
"""

from typing import Any, Callable


class LazyValue:
    """A deferred, cached computation: the Python analog of OCaml's
    `lazy expr` and `Lazy.force`."""

    def __init__(self, thunk: Callable[[], Any]) -> None:
        """Store the zero-argument callable `thunk`; do NOT call it yet."""
        self.dfr_calc = thunk
        self.thunk_val = None
        self.evaluated: bool = False
    

    def force(self) -> Any:
        """Call the thunk on the first invocation and cache the result;
        return the cached value on every later call. The thunk must never
        execute more than once."""
        if (self.is_evaluated()):
            return self.thunk_val
        else:
            print("evaluating thunk...")
            self.thunk_val = self.dfr_calc()
            self.evaluated = True
            return self.thunk_val


    def is_evaluated(self) -> bool:
        """True if this value has already been forced, False otherwise."""
        return self.evaluated

    def map(self, f: Callable[[Any], Any]) -> "LazyValue":
        """Return a new LazyValue that, when forced, applies f to the result
        of forcing self. The new thunk must be a closure capturing self and f."""
        def mapped_thunk():
            return f(self.force())
        return LazyValue(mapped_thunk)


if __name__ == "__main__":
    # TODO (optional): your own tests here
    thing = lambda: 67
    mapping = lambda value:str(value)

    lazy_filler = LazyValue(thing)
    lazy_filler.force()
    try:
        assert lazy_filler.force() == thing()
    except AssertionError:
        print("unexpected eval, expected 67")
    try:
        assert lazy_filler.is_evaluated() == True
    except AssertionError:
        print("unexpected eval, expected True")
    lazy_mapped = lazy_filler.map(mapping)
    try:
        assert lazy_mapped.force() == mapping(thing())
    except AssertionError:
        print("unexpected eval, expected '67'")

