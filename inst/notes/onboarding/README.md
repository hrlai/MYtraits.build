# Onboarding: start here

MYtraits is a trait database for the flora of Malaysia. It is built with
[traits.build](https://github.com/traitecoevo/traits.build), the same pipeline
as [AusTraits](https://austraits.org/), and read with
[traits.use](https://github.com/traitecoevo/traits.use).

MYtraits is a work in progress and has no public release yet. There is no
Zenodo record and no DOI, so you build the database on your own computer from
this repository. Please do not share the database or these notes beyond the
project team.

Read these in order:

1. [Structure](01-structure.md): what is where in this repository, and how a
   build runs.
2. [Build locally](02-build-locally.md): install R and the packages, then
   build `export/data/curr/MYtraits.rds`.
3. [Read and use](03-read-and-use.md): load the database in R and work with
   it through `traits.use`.

For what the database holds now (datasets, taxa, traits and coverage), see
the [coverage summary](../flora_coverage/flora_summary.md).
