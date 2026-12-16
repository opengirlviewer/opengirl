## What changes

<!-- One change per pull request. What does it do, in a sentence or two? -->

## Why

<!-- The bug or need. Link the issue if there is one. -->

## How I checked it

- [ ] `tools\qc_local.ps1` says PASS (paste its first summary line):
- [ ] New pure logic has QuickCheck properties; a new selftest has a must-fail control
- [ ] For speed or memory: before and after numbers, and how I measured them

## Checklist

- [ ] A new feature is on by default (any switch only turns it off: `OPENGIRL_X=0`)
- [ ] Engine C++ stays in `engine/`; `src/` and `app/` stay Haskell
- [ ] No other viewer's source code was copied, paraphrased or described
- [ ] I wrote this code (or say where it came from), and I license it under LGPL-2.1 as in `CONTRIBUTING.md`
