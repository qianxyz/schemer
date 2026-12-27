# TODO

Things to do for the Haskell interpreter.

## Next

- [ ] Command line: `schemer [-i] [FILE | -c CODE]`
  - No arguments: start the REPL. `FILE` or `-c CODE`: run it and exit.
  - `-i`: start the REPL afterwards, keeping the definitions, even after an error.
  - Print each result as soon as it is evaluated, and stop at the first error.
  - Exit with 1 on an error, and 2 on bad usage.
  - Parse flags with `System.Console.GetOpt` from `base`.
- [ ] Golden tests: run `schemer FILE` on a few programs and compare the output with saved files. Needs the command line first.
  - Write a few interesting programs that together cover most of the language, like `integrate-system` in the R5RS example section.
  - Some can be adapted from the book, like the Y combinator and `value`.
- [ ] README: how to build and run.

## Improvements

- [ ] Show the file name in syntax errors, instead of always `"scheme"`.
- [ ] `display`, as an `IOPrimitive`. Files could then stop printing every result.
- [ ] `(exit)`, as an `IOPrimitive`.
- [ ] Several expressions in a `lambda` body, to allow local `define`s.
- [ ] Load `stdlib.scm` automatically, into a frame with the primitives below user definitions, so that redefining `+` can't break `add1`.
  - `load` and the REPL should define things in the user frame.
  - Decide how to find `stdlib.scm` when not running from the repo, e.g. by embedding it in the executable.

## Long term: The Seasoned Schemer

Run the code from the sequel as well. The two big ones are the [extensions suggested by the tutorial](https://en.wikibooks.org/wiki/Write_Yourself_a_Scheme_in_48_Hours/Conclusion):

- [ ] `call/cc`. Escaping is not enough: chapter 19 also re-enters continuations after they have returned.
- [ ] Macros, with `define-syntax` and `syntax-rules`. Needed to define the book's `letcc` and `try` using `call/cc`.

Also needed:

- [ ] `let` and `letrec`, by rewriting them to `lambda` (and `set!`), or as macros.
- [ ] `begin`, and several expressions in `let` and `letrec` bodies, as for `lambda` above.
- [ ] `set-cdr!`, for chapter 18. Needs mutable and dotted pairs, so a different representation of lists.

## Differences from standard Scheme

Fine for the book, so only fix these if needed.

- `eq?` is always `#f` for lambdas, non-empty lists and strings, even comparing one with itself.
- `cons` needs a list as its second argument, as there are no dotted pairs.
- `+`, `-`, `*`, `=`, `<` and `>` take exactly two arguments.
- Numbers are non-negative integers when written in source.
- `if` needs both branches, and `cond` clauses are exactly `(test expression)`.
- Lambdas can't take a variable number of arguments.
