---
synopsis: "`plan.json` gives the settings that each unit is configured with"
packages: [cabal-install]
prs: 12676
---

Each configured unit in `plan.json` has a new field, `build-settings`. It
gives the settings that cabal configures the unit with, such as
`optimization`, `library-profiling`, `shared`, `extra-lib-dirs`,
`program-locations` and `program-options`. Each key is named after the field
of the project file that sets it. The values are the ones that cabal decided
on, which can differ from what the user asked for. For example, cabal builds
a profiling library for a package if a package that depends on it needs one.
