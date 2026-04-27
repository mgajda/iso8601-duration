# Revision history for iso8601-duration

## 0.2.0.0  -- 2026-04-27

* **Breaking:** `DurSecond`'s payload changes from `Integer` to
  `Data.Fixed.Pico` to support the decimal-fraction seconds required
  by XML Schema `xs:duration` (e.g. `PT1.5S`, `PT0.001S`).
  Migration: existing call sites that pattern-match `DurSecond n`
  now bind `n :: Pico`; integer literals continue to work via `Num`.
  The parser rejects fractional precision finer than picoseconds
  (sub-10⁻¹² s) rather than truncating silently. The formatter strips
  trailing zeros, so `PT1S` and `PT1.5S` round-trip without spurious
  decimals.

## 0.1.3.0  -- 2026-04-27

* Add `SignedDuration`, `Sign`, `signedDuration`, `parseSignedDuration`,
  `formatSignedDuration`, `formatSignedDurationB`, and
  `addSignedDuration` to support the optional leading minus sign
  required by XML Schema `xs:duration` (and ISO 8601-2:2019).
  Existing `Duration` API is unchanged.

## 0.1.2.1  -- 2025-06-26

* Relaxed version bounds and properly specify build-tool-depends

* First version. Released on an unsuspecting world.
## 0.1.0.0  -- YYYY-mm-dd

* First version. Released on an unsuspecting world.
