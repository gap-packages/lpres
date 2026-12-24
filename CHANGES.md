This file describes changes in the lpres package.

## 1.2.0 (2026-12-24)

- Use ACE for coset enumeration whenever both ACE and lpres are loaded, in
  either order; this now requires GAP 4.13 (#31)
- Fix wrong presentations of covering groups if a generator of infinite order
  follows one of finite order (#51)
- Fix `IsomorphismLpGroup` for subgroups: the images were not in its range
  (#41)
- Fix `NqEpimorphismNilpotentQuotient` returning a group instead of a map for
  some groups with a largest nilpotent quotient (#46)
- Fix an error in the Schur multiplier functions for classes exceeding the
  nilpotency class; they now return `fail` (#52)
- Raise a clear error if `IsInvariantLPresentation` cannot decide (#48)
- Update Laurent Bartholdi's contact data and add the GAP Team as
  co-maintainer (#33)

## 1.1.2 (2026-05-22)

- Fix a path in the ParGAP instructions in the manual (#27)

## 1.1.1 (2024-07-12)

- Stop trying to read a non-existing file when loading the package (#24)

## 1.1.0 (2024-07-08)

- Fix the argument order of `FreeEngelGroup` and `FreeNilpotentGroup`, and of
  `FreeBurnsideGroup` in the manual

## 1.0.3 (2022-03-20)

- Complete the 1.0.2 fix for empty lists of weights in `NilpotentQuotient` and
  `NqEpimorphismNilpotentQuotient`

## 1.0.2 (2022-03-19)

- Fix `NilpotentQuotient` and `NqEpimorphismNilpotentQuotient` for empty lists
  of weights (incomplete, see 1.0.3)
- Fix a warning shown by `LoadPackage("lpres" : OnlyNeeded)` (#22)

## 1.0.1 (2018-11-14)

## 1.0.0 (2018-09-19)

## 0.4.3 (2018-06-14)

## 0.4.2 (2017-12-08)

## 0.4.1 (2017-02-24)

## 0.4.0 (2017-02-24)

## 0.3.1 (2016-05-07)

## 0.3.0 (2016-05-07)

## 0.2.0 (2016-04-21)

## 0.1.1 (2016-04-04)

## 0.1.0 (2016-03-09)
