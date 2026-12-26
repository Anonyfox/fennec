# fennec.fur

[Fur](https://github.com/fennec-ml/fur) with what an app of Fennec adds to it.

| Lib | Role |
|---|---|
| `fennec.fur` | Fur with the models of an app: `Data.model` and `Island.v` take a Sift codec. The parts of an app have `-open Fennec_fur` in their flags |
| `fennec.fur.ppx` | `fur.ppx`, the files of `web/handlers/` and `web/methods/`, queries and `[@@deriving collection]`, in one process |
| `fennec.fur.form` | typed forms in the browser, bound to a Sift codec |
| `fennec.fur.handler` | handlers that are components |

The bundles of an app, for its rules, are made in [`cli/bundles`](../../cli/bundles).
