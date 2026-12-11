# Onboarding: start here

MYtraits is a trait database for the flora of Malaysia. It is built with
[traits.build](https://github.com/traitecoevo/traits.build), the same pipeline
as [AusTraits](https://austraits.org/), and read with
[traits.use](https://github.com/traitecoevo/traits.use).

MYtraits is a work in progress and has no public release yet. There is no
Zenodo record and no DOI, so you build the database on your own computer from
this repository. Please do not share the database or these notes beyond the
project team.

## Before you use MYtraits

MYtraits is not yet ready for general use. Many values still await checking
by local experts, and some are pending verification against their sources. If
you would like to use MYtraits, please contact Hao Ran Lai
([GitHub](https://github.com/hrlai),
[ORCID](https://orcid.org/0000-0001-6871-0146)) first. We can then tell you
which parts of the database are ready for your purpose.

MYtraits strongly encourages its users to collaborate with local researchers
in Malaysia, to uphold the capacity-building spirit of the project.

Read these in order:

1. [Structure](01-structure.md): what is where in this repository, and how a
   build runs.
2. [Build locally](02-build-locally.md): install R and the packages, then
   build `export/data/curr/MYtraits.rds`.
3. [Read and use](03-read-and-use.md): load the database in R and work with
   it through `traits.use`.

For what the database holds now (datasets, taxa, traits and coverage), see
the [coverage summary](../flora_coverage/flora_summary.md).
