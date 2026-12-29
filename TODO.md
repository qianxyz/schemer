# TODO

Things to do for the Haskell interpreter.

## Load the stdlib automatically

For now, programs load it themselves with `(load "stdlib.scm")`.

- [ ] Embed `stdlib.scm` in the executable with Template Haskell (`addDependentFile`, `runIO`, `stringE`), so that it's found from any directory. List it in `extra-source-files` so that editing it triggers a rebuild.
- [ ] Add a `standardEnv` to `Schemer.hs` that evaluates it on top of `primitiveEnv`, and use it in `Main.hs`.
- [ ] Decide whether user code gets its own frame.
  - Sharing one frame with the stdlib is simpler, but redefining a function like `zero?` also changes the stdlib functions that use it, like `even?`.
  - With an empty frame on top for user code, `define` can't affect the stdlib (`set!` still can). The `load` primitive then has to use the user frame, so define it in `standardEnv` instead of `primitiveEnv`. `evalFile` doesn't change, since it's given its environment.
- [ ] Remove `(load "stdlib.scm")` from the tests.

## Long term: The Seasoned Schemer

Run the code from the sequel as well. The two big ones are the [extensions suggested by the tutorial](https://en.wikibooks.org/wiki/Write_Yourself_a_Scheme_in_48_Hours/Conclusion):

- [ ] `call/cc`. Escaping is not enough: chapter 19 also re-enters continuations after they have returned.
- [ ] Macros, with `define-syntax` and `syntax-rules`. Needed to define the book's `letcc` and `try` using `call/cc`.

Also needed:

- [ ] `let` and `letrec`, by rewriting them to `lambda` (and `set!`), or as macros.
- [ ] `begin`, and several expressions in `let` and `letrec` bodies, as in `lambda`.
- [ ] `set-cdr!`, for chapter 18. Needs mutable and dotted pairs, so a different representation of lists.

## Differences from standard Scheme

Fine for the book, so only fix these if needed.

- `eq?` is always `#f` for lambdas, non-empty lists and strings, even comparing one with itself.
- `cons` needs a list as its second argument, as there are no dotted pairs.
- `+`, `-`, `*`, `=`, `<` and `>` take exactly two arguments.
- Numbers are non-negative integers when written in source.
- `if` needs both branches, and `cond` clauses are exactly `(test expression)`.
- Lambdas can't take a variable number of arguments.
