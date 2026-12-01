---
synopsis: "Add `platformDefines'`, which takes a compiler id and a platform"
packages: [Cabal]
prs: TODO
---

`Distribution.Simple.PreProcess` exports a new function, `platformDefines'`.
It gives the same C preprocessor definitions as `platformDefines`, such as
`__GLASGOW_HASKELL__` and `linux_HOST_OS`, but it takes a `CompilerId` and a
`Platform` instead of a `LocalBuildInfo`. This is for a tool that knows what a
package is built with but hasn't configured the package itself, for example
from the `compiler-id`, `os` and `arch` of `plan.json`.
