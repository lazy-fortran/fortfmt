# fortfmt

Formats Fortran source: text in, text out, one style. A small library in Fortran for the command `fo fmt` of [fo](https://github.com/lazy-fortran/fo), for editors, and for programs
that write Fortran.

```fortran
use fortfmt, only: format_source
call format_source(source, formatted, error)                                      ! indentation of the source, 132 characters
call format_source(source, formatted, error, indentation=4, line_length=88)
```

`error` is empty, or says why `formatted` is the unchanged source. Before and after have the same tokens and comments, otherwise it is an error.
FortFront keeps the tokens in module variables, so a program formats one text at a time.

| Source | Result |
|---|---|
| `if(n==1.and..not.b)x=f(a,b,key=1)` | `if (n == 1 .and. .not. b) x = f(a, b, key=1)` |
| `integer,parameter::n=3` | `integer, parameter :: n = 3` |
| `x(i+1) = 2*a + b`, `n    = 0  ! aligned` | unchanged |

[test/cases.txt](test/cases.txt) shows the style by examples. Fixed form is still missing, and `fo fmt` has a formatter of its own until fortfmt replaces it.

The program `fortfmt [-i INDENTATION] [-l LENGTH] FILE...` formats files in place, for tests.
It needs 0.3 s for 100,000 lines.

[PLAN.md](PLAN.md) describes design and order, the [design of the toolchain](https://github.com/lazy-fortran/.github/blob/main/TOOLCHAIN.md) the borders to the other projects.

MIT license.
