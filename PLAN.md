# Plan of fortfmt

## Design

- It works on the tokens of [FortFront](https://github.com/lazy-fortran/fortfront), with comments, blank lines and line breaks. The tree only gives the depth of nesting. Printing from the tree would lose
  what a person has arranged.
- It changes space between tokens, indentation, and the break of lines that are too long. Nothing else: no words, no order, no upper and lower case.
- Afterwards it compares the tokens before and after. If they differ in more than space and continuation marks, the text stays as it was and an error is returned.
- Two settings: indentation and line length.
- One procedure: text and settings in, text or error out. No files, no state. Finding files and storing results is the task of fo.
- Fixed form is formatted as fixed form.

## Steps

1. [ ] FortFront keeps comments and line breaks with their places.
2. [ ] Free form. Done when all of our repositories keep their tokens, a second pass changes nothing, and gfortran gives equal object files before and after.
3. [ ] `fo fmt` uses it, the formatter in fo is deleted.
4. [ ] [fortgen](https://github.com/lazy-fortran/fortgen), fortad and fortsym use it for generated code, where it can replace code of theirs.
5. [ ] Fixed form.

## Measures

- 100,000 lines in less than 0.5 s.
- Unfinished source is not damaged: what cannot be read stays as it is.
