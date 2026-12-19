# Revision history for named-text


## Planned for NEXT release


## 1.2.6.0 -- 2026-12-17

* Updated constraints to allow aeson 2.3 (by: Mika Tammi).

## 1.2.5.0 -- 2026-08-23

* Added `NameUtilities` class, which defines the following methods:

  - `dropName`
  - `dropNameWhile`
  - `dropNameWhileEnd`
  - `takeName`
  - `breakName`
  - `breakOnName`
  - `isPrefixOfName`
  - `isSuffixOfName`
  - `isInfixOfName`
  - `unconsName`

  There are instances of the above (which function similarly to their `Data.Text`
  equivalents) for many--but not all--Name Styles.  Notably there are no
  instances for `Secure` style names because that would allow leakage of the
  secure name, nor for `HTMLStyle` or `JSONStyle` names due to the risk of
  corrupted results due to the structured contents of those styles.
* Updated `CaseInsensitivePreserve` implementation internally to use `toCaseFold`
  instead of `toCaseLower` for various operations.  This should have no impact
  but _may_ change the behavior of `Eq`, `Ord`, or `Hashable` operations.
* Internal optimizations.

## 1.2.4.0 -- 2026-07-04

* Allow building with GHC 9.14.

* Added Language.Haskell.TH.Syntax.Lift instance for Named, allowing it to be
  used in Template Haskell splices.

## 1.2.3.0 -- 2026-03-10

* Added CaseInsensitivePreserve style, which functions similarly to
  CaseInsensitive style in that it performs comparisons in a case insensitive
  manner, but it stores and divulges the text in the original case.

## 1.2.2.0 -- 2024-10-26

* Allow building with GHC 9.12.

## 1.2.1.0 -- 2024-09-19

* Allow building with GHC 9.8 and 9.10.

## 1.2.0.0 -- 2024-07-23

* Remove default Eq, Ord, and Hashable instances for all Named. An explicit or
  derived instance must be declared for each NamedStyle and/or nameOf variant.
  This is to allow a particular NamedStyle or nameOf variant to override the
  instance implementation of these functions.  Instances are provided the UTF8,
  CaseInsensitive, Secure, HTMLStyle, and JSONStyle Named so any module using
  only those styles will be backward compatible, but any external named instances
  will likely need Eq, Ord, and Hashable instances provided.
* Add HTML NameStyle and conversions between HTML and UTF8 name styles.
* Add conversion from UTF8 to CaseInsensitive name styles (but not the reverse).
* Remove deprecated functions: name, caselessName, secureName

## 1.1.4.0 -- 2023-10-01

* Update to allow Sayable 1.2.0.0

## 1.1.3.0 -- 2023-06-20

* Allow build with GHC 9.6.

## 1.1.2.0 -- 2023-01-17

* Updated sayable package upper bound to < 1.2.

## 1.1.1.0 -- 2022-12-28

* Added optional Data.Name.JSON providing `JSONSchema` with Aeson `ToJSON` and
  `FromJSON` instances.
* Additional tests.
* Added README and updated nix flake.

## 1.1.0.0 -- 2022-12-28

* Added tests and enhanced haddock.
* Re-organized implementation, removing extraneous definitions.
* The `name` and `caselessName` functions are deprecated in favor of `nameText`.
* General, overlappable `Prettyprinter` `Pretty` instance for all `Named`.
* Changed from `Named style sym` to `Named style nameOf`.
* Fixed `convertStyle` to use the proper `fromText` instance.
* Added `NameText` constraint to `viewSomeNameStyle` first argument signature.
* Added `nameLength` and `nullName` utility functions.

## 1.0.1.0 -- 2022-12-23

* Specific GHC support range for GHC 8.8--9.4
* Small cabal file adjustments.

## 1.0.0.0 -- 2022-06-29

* First independent version.
