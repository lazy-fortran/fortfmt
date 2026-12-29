# Plan of fortfmt

## Design

- It works on the tokens and comments of [FortFront](https://github.com/lazy-fortran/fortfront). The depth of nesting follows from the words at the beginning of each statement.
  So source that is not finished has a depth as well. Printing from the tree would lose what a person has arranged.
- It changes space between tokens, indentation, and the break of lines whose code is too long. Nothing else: no words, no order, no upper and lower case.
- Two or more blanks between tokens stay, because they align something. The blanks around `+`, `-`, `*`, `/` and `//` stay, because they show the order of evaluation.
- Afterwards it compares the tokens and comments before and after. If they differ, the text stays as it was and an error is returned.
- Two settings: indentation, by default that of the source, and line length, by default 132.
- One procedure for a whole text and one for the statement at the cursor of an editor: text and settings in, text or error out. No files, no state. Finding files and storing results is the task of fo.
- Fixed form is formatted as fixed form.

## Steps

1. [x] FortFront lists comments with their places.
2. [x] Free form. Done when all of our repositories keep their tokens, a second pass changes nothing, and gfortran gives equal object files before and after.
3. [x] `fo fmt` uses it, the formatter in fo is deleted.
4. [ ] [fortgen](https://github.com/lazy-fortran/fortgen), fortad and fortsym use it for generated code, where it can replace code of theirs.
5. [ ] Fixed form.

## Measures

- 100,000 lines in less than 0.5 s.
- Unfinished source is not damaged: what cannot be read stays as it is.
