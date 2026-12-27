# At any size, and always right

Three programs that write an app of any size, run `fennec dev` on it and save files as people and agents do.

```sh
dune build @install test/scale
export OCAMLPATH=$PWD/_build/install/default/lib PATH=$PWD/_build/install/default/bin:$PATH
export CAML_LD_LIBRARY_PATH=$PWD/_build/install/default/lib/stublibs
./_build/default/test/scale/measure.exe --areas 100 --apps 10   # how long each kind of save takes
./_build/default/test/scale/same.exe --steps 50                 # whether it says and serves what dune makes of it
./_build/default/test/scale/warm.exe --steps 80                 # the compiler's part of it alone
```

An area is twelve modules (`grown.mli`), so `--areas 100` is an app of 1,200 and `--areas 400` one of 4,800.

**`measure`** saves a file of each kind (`saves.ml`), waits for the verdict that an agent gets, then for the page that a browser gets, and puts
the budgets beside it. Each round is about other files, for the first save of a file has to be as fast as any. The budgets are the same at any size: what a save costs depends on what it touches. Look at the load of the machine first,
and compare two versions by turns.

**`same`** takes random steps: a save, several at once, the next one while the last is being worked on, one undone, all undone, a file moved,
one deleted that others need. The same files lie in a second folder, where a plain `dune build` makes the server. After each step both have to name the
same broken files and the same failing tests, or serve the same pages and scripts. `--seed` repeats a run. With an odd one the
app lies in a folder of its project, with an even one it is the project; `--below FOLDER` says it outright.

**`warm`** leaves the server, the browser and the tests out: it is `cli/loop`, which runs dune's own commands itself, long before dune does. Without `--steps` it
measures each kind of save, and with it takes random ones in quick succession. Either way dune builds the same files in the end, and every compiled
file has to have the same bytes.
