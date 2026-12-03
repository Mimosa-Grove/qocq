# Vendored decoder provenance

The `quint_parse.ml`, `ir.ml`, `ir_decode.ml` and `sha256.ml` files in this
directory are copies from the quint-audit repository at commit
`062bc72` (decision D-1 pins that commit).

- Origin: quint-audit, `lib/` tree, commit `062bc72`.
- Licence: AGPL-3.0-or-later, as the origin repository.
- The copies are byte-identical to the origin files at that commit. In the
  origin repository, `git diff 062bc72 HEAD` is empty at all four paths, so the
  bytes also match the current origin HEAD; the pin names `062bc72` because that
  is the reviewed commit the pilot measured.

| file | sha256 |
|---|---|
| `ir.ml` | `9870192e77efd77c29a48d2d29a2e68ce9dfccec38e7ad7a574102ab9c71da97` |
| `ir_decode.ml` | `b954e716b2c1e0b987221031385c9690ecf15dccd707a99abc5e0bb1001fbda8` |
| `quint_parse.ml` | `62424a220e462fbcc26888f241f608f076be7f34f0f2cb4e633081f5b3a2ff74` |
| `sha256.ml` | `e41dfe58a9b58209b6803dc34f06a18b6cb1b645ff7b40514b0f93f546797416` |

The decoder runs `quint parse` as an argv vector and decodes the JSON parse
output into the typed IR in `ir.ml`. It is the only Quint reading path in this
package; no parser is reimplemented here.

`ir.ml` carries the origin repository's header comment. That comment names the
origin licence; the copies keep it unchanged so the provenance is readable in
the bytes themselves.
