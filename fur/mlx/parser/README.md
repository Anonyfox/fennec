# The parser

The parser of [mlx](https://github.com/ocaml-mlx/mlx) 0.11 by Andrey Popp, which is OCaml's own with elements in it. It is under
the licence of OCaml, see `LICENSE`. The files are as they come from there: change nothing in them. Only
`shim/` has a change of ours: it tells of a mistake with the part of ppxlib that is OCaml's syntax, so `fur` starts without the rest.

- `parser/` is the lexer and the grammar, `Fur_mlx_parser.Parse.implementation` reads a file
- `rt/` is what the grammar is written with
- `shim/` is what these want of compiler-libs

It makes the tree of OCaml 5.1, and ppxlib makes that of the running compiler of it, so a new OCaml needs no new parser. Only new
syntax does: then take these files from the next mlx, and `dune runtest` says whether every `.mlx` still reads as before.
