# Python

- Records: `@dataclass(frozen=True, slots=True)`, tuples, `NamedTuple`. Update with `dataclasses.replace`. Annotate with `Final`; Python has no const, so never rebind a name. No mutable default arguments.
- Sum types: a union of frozen dataclasses, `State = Idle | Loading | Done`, consumed with `match` and a final `case _: assert_never(s)`. `Literal` or `Enum` when there is no payload.
- Ids and units: `NewType("UserId", str)`, created by a parse function only.
- Errors: return `Ok | Err` (small frozen dataclasses) or a union such as `Parsed | ParseError`. Plain `X | None` is fine for Option; handle `None` explicitly. `raise` only at the edge.
- Parsing: validate once at the edge into the typed record (pydantic or attrs if already used). Inside, no isinstance checks on typed values.
- Loops: comprehensions, generator expressions, `map`, `functools.reduce`, `itertools`, `dict` comprehensions. No `for` that appends to an outer list in logic.
- Effects: file, network, `datetime.now()`, `random` and `print` stay at the edge; pass clocks and readers in as parameters. `async` at the edge only.
- Avoid: classes with mutable attributes, module-level mutable state, in-place `list.sort()` / `.append()` on arguments (use `sorted`, `[*xs, y]`), bare `except`.
