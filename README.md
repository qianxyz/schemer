# Schemer

Code examples from *The Little Schemer*, and two small Scheme interpreters (in Python and Haskell) that can run them.

The interpreters support a small subset of Scheme, with just enough features for the book. Functions that the book takes for granted, like `atom?` and `add1`, are defined in `little-schemer/book.scm`.

## Usage

Run everything from the root of the repo, because the paths in `load` are relative to the current directory.

### Python

```sh
python3 scheme.py                  # start the REPL
python3 scheme.py source.scm       # run a file; add -i to start the REPL afterwards
```

### Haskell

```sh
cabal build
cabal run schemer                              # start the REPL
cabal run schemer -- FILE                      # run a file
cabal run schemer -- -c '(display (+ 1 2))'    # run code
cabal run schemer -- -i source.scm             # run a file, then start the REPL
./test.sh                                      # run the programs in tests/
```

## References

- [The Little Schemer](https://mitpress.mit.edu/9780262560993/the-little-schemer/) - the book, from MIT Press
- [Write Yourself a Scheme in 48 Hours](https://en.wikibooks.org/wiki/Write_Yourself_a_Scheme_in_48_Hours) - Haskell tutorial
- [lis.py](https://norvig.com/lispy.html) - Peter Norvig's Scheme interpreter in Python
- [R5RS](https://schemers.org/Documents/Standards/R5RS/HTML/) and [R7RS](https://small.r7rs.org/) - the Scheme standards
- [MIT/GNU Scheme](https://www.gnu.org/software/mit-scheme/) - reference Scheme implementation
- [Y combinator](https://en.wikipedia.org/wiki/Fixed-point_combinator#Y_combinator) - Wikipedia
