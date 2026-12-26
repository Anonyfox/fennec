# fennec.fur

[Fur](https://github.com/fennec-ml/fur) with what an app of Fennec adds to it.

| Lib | Role |
|---|---|
| `fennec.fur` | Fur with the models of an app: `Data.model` and `Island.v` take a Sift codec. The parts of an app have `-open Fennec_fur` in their flags |
| `fennec.fur.ppx` | `fur.ppx`, pages, forms, methods and addresses, queries and `[@@deriving collection]`, in one process |
| `fennec.fur.form` | typed forms in the browser, bound to a Sift codec |
| `fennec.fur.handler` | what both sides need of a page with a `load` |

What is made of the names of an app's files, its routes, links and scripts, is in [`fennec/layout`](../layout).
