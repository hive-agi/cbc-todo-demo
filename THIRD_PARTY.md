# Third-party software

This repository holds no file from another project. The certificates in
`resources/evidence` were made by this repository's own commands
(`todo.prove`, `todo.prove-machine`).

The build downloads the libraries below. Each keeps its own licence. The jar of
`clojure -T:build uber`, and an image made from it, contain the libraries marked
"in the jar", so pass their notices on when you distribute one. The libraries
bring further ones with them; `clojure -X:deps tree` lists them all.

| library | licence | in the jar |
|---|---|---|
| org.clojure/clojure | EPL-1.0 | yes |
| http-kit/http-kit | Apache-2.0 | yes |
| metosin/malli | EPL-2.0 | yes |
| metosin/jsonista | EPL | yes |
| com.google.protobuf/protobuf-java, protobuf-java-util | BSD-3-Clause | yes |
| io.github.hive-agi/hive-domain | LicenseRef-MITNC-1.1 | yes |
| io.github.hive-agi/hive-ansatz, hive-dsl, hive-spi | MIT | yes |
| org.clojure/clojurescript | EPL-1.0 | no, but its output is in `app.js` |
| org.replikativ/ansatz | Apache-2.0 | no |
| org.clojure/test.check | EPL-1.0 | no |
| io.github.clojure/tools.build | EPL-1.0 | no |
| nrepl/nrepl | EPL | no |
