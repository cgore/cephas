# AGENTS.md

This repository is Cephas, a Common Lisp library for GPU-based AI.  The product description is in `README.md`.  Do not restate it in source comments.

The implementation language is Common Lisp.  GPU work goes through Chorus.  Model code, training code, and the host program are Lisp.  Kernels are Chorus kernel forms, reached through the generic backend when Chorus provides that launcher.

## Chorus

Depend on the ASDF system `:chorus`.  Call the generic backend, package `chorus/backend`: `*backend*`, `current-backend`, `use-backend`, `with-backend`, `list-devices`, and `device`.  That interface selects CUDA, Apple silicon, or AMD according to the machine.  Cephas code does not name a backend.

Leave `chorus/cuda`, `chorus/apple-silicon`, `with-cuda`, and the driver API inside Chorus.  A GPU operation that the generic backend does not yet offer is a change to Chorus, and Cephas waits for that interface.

Use Sigma whenever it already provides the utility.  Load `:sigma` and use the specific package (`sigma/behave`, `sigma/sequence`, `sigma/string`, `sigma/control`, `sigma/numeric`, `sigma/hash`, and the others).  Call `sigma:use-all-sigma` only in a scratch listener.  Library code names the package it uses.

Livermore is a sibling repository, the evolutionary rules-based library.  Leave it out of `:depends-on` and out of the packages this system uses.

Chorus is MIT.  Sigma is 3-clause BSD.  Another library is acceptable when its license is compatible with the 3-clause BSD terms in the file headers.  A compatible license lets Cephas depend on the library while Cephas's own code stays 3-clause BSD.  Permissive licenses meet that test, including BSD, MIT, ISC, the Apache License 2.0, and public-domain dedications.  A copyleft license does not.  Keep that library's copyright and license notice with any code you vendor.

On this machine Chorus is `D:\Programming\Lisp\chorus` and Sigma is `D:\Programming\Lisp\sigma`.

## Style

Follow Sigma's layout.  Indent two spaces.  In `defpackage`, put `:use` and `:export` on their own lines and list one symbol per line.  Give each function, macro, generic, and class a docstring.  Two spaces follow a sentence-ending period.  Put the `behavior` form immediately after the definition it tests.

Our own predicates end in `?`.  An in-place macro ends in `f`.

The top-level package is `:cephas`.  Nested names use `/`, as in `:cephas/model`.  Files live under `source/`.

In the ASDF system, a component's `:depends-on` names the siblings it uses directly.

## Testing

Make all code well tested.  Cover the behavior you add or change, including the edges that change can break.  Run the tests before you commit.

Write those tests with Sigma's `sigma/behave` package.  Group examples with `behavior` and `spec`.  Assert with `should`, `should-not`, `should-be-a`, `should-be-null`, `should-be-true`, `should-be-false`, and the generated comparators such as `should=` and `should-equal`.

A load-time example must run on a machine with no GPU.  `devices` may signal `chorus/backend:backend-unavailable` when the current backend cannot see a device.  Do not call it from a top-level `behavior`.

## Copyright and license

The license is the 3-clause BSD notice at the top of each source file.  Leave that text as it is written.

A new source file carries that notice at the top, each line prefixed with `;;;; `.  The copyright year is the year of the file.  When you edit a file in a later year, make the year a range from the first year on the notice through the year of the edit.

The notice names Christopher Mark Gore.  `Soli Deo Gloria` stays on the following line.

## Documentation

The manual is LaTeX in `documentation/`, in the same shape as Livermore.  The book is `cephas.latex`.  It inputs `copyright.latex` and `introduction.latex`, and a package chapter `name-package.latex` as each package arrives.  The bibliography is `cephas.bib`.  `make` in that directory builds `cephas.pdf`.

## Git

The branch is `master`.  Do not rename it to `main`.  Do not force-push.

The object format is SHA-256.  Leave it so.

The remote is `https://github.com/cgore/cephas.git`.
