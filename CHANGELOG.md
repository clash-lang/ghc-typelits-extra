# Changelog for the [`ghc-typelits-extra`](http://hackage.haskell.org/package/ghc-typelits-extra) package

## 0.5.4 *May 13th 2026*
* Bump ghc-tcplugin-api to prepare for inclusion into stackage

## 0.5.3 *March 19th 2026*
* Do not require equality to unit constraint for wanted InEqs for `CLog` and `CLogWZ`.
* Fix wrong reification from `CLogWZ` to `CLog` causing GHC panic. [#71](https://github.com/clash-lang/ghc-typelits-extra/issues/71)
* Do not emit new wanteds for given `CLogWZ ~ CLog` equalities. [#73](https://github.com/clash-lang/ghc-typelits-extra/issues/73)

## 0.5.2 *December 3rd 2025*
* Add `CLogWZ`, an extension of 'CLog', which returns the additional third argument in case the second argument is zero
* Add rewrite rules for `Min`, `Max`, `FLog`, `CLog`, and `Log`

## 0.5.1 *October 21st 2025*
* Compatibility with `ghc-typelits-natnormalise` 0.9.1 release

## 0.5.0 *October 17th 2025*
* Add support for GHC 9.14
* Uses https://hackage.haskell.org/package/ghc-tcplugin-api to make supporting new GHC versions easier
* Support for GHC versions older than 8.8 is dropped

## 0.4.8 *March 4th 2025*
* Add support for GHC 9.12.1

## 0.4.7 *May 22nd, 2024*
* Add support for GHC 9.10.1
* Fix Plugin silently fails when normalizing <= in GHC 9.4+ [#50](https://github.com/clash-lang/ghc-typelits-extra/issues/50)
* Fix faulty lookup for `Mod` and `Div` in GHC >= 9.2

## 0.4.6 *October 10th 2023*
* Support for GHC-9.8.1

## 0.4.5 *February 20th 2023*
* Support for GHC-9.6.0.20230210

## 0.4.4 *October 21st 2022*
* Add support for GHC 9.4

## 0.4.3 *June 18th 2021*
* Add support for GHC 9.2.0.20210422

## 0.4.2 *January 1st 2021*
* Add support for GHC 9.0.1-rc1

## 0.4.1 *November 10 2020*
* Reduce `n <=? Max (n + p) p` to `True`

## 0.4 *March 9 2020*
* `Max` short-circuits on zero, but is stuckness preserving. i.e. `Max (0-1) 0` reduces to `(0-1)`
* Reduce inside arithmetic equations. e.g. `1 + a ~ Max 0 a + CLog 2 2`

## 0.3.3 *February 6th 2020*
* Add support for GHC 8.10.1-alpha2

## 0.3.2 *January 18th 2020*
* Fix https://github.com/clash-lang/clash-compiler/issues/1019

## 0.3.1 *August 26th 2019*
* Reduce `a <=? Max a b` to `True`
* Reduce `n ~ (Max a b) => a <=? n` to `True`
* Prove `Max (1 + n) 1 ~ (n+1)`

## 0.3 *September 14th 2018*
* Move `KnownNat2` instances for GHC 8.4's `Div` and `Mod` from `ghc-typelits-extra` to `ghc-typelits-knownnat`

## 0.2.6 *Julty 10th 2018*
* Add support for GHC-8.6.1-alpha1

## 0.2.5 *May 9th 2018*
* Add support for ghc-typelits-natnormalise-0.6

## 0.2.4 *January 4th 2018*
* Add support for GHC-8.4.1-alpha1

## 0.2.3 *May 15th 2017*
* Support GHC 8.2
* `Max`, `Min`, `GCD`, and `LCM` now have a commutativity property [#9](https://github.com/clash-lang/ghc-typelits-extra/issues/9)
* Reduce `GCD 0 x` to `x` [#9](https://github.com/clash-lang/ghc-typelits-extra/issues/9)
* Reduce `GCD 1 x` to `1` [#9](https://github.com/clash-lang/ghc-typelits-extra/issues/9)
* Reduce `GCD x x` to `x` [#9](https://github.com/clash-lang/ghc-typelits-extra/issues/9)
* Reduce `LCM 0 x` to `0` [#9](https://github.com/clash-lang/ghc-typelits-extra/issues/9)
* Reduce `LCM 1 x` to `x` [#9](https://github.com/clash-lang/ghc-typelits-extra/issues/9)
* Reduce `LCM x x` to `x` [#9](https://github.com/clash-lang/ghc-typelits-extra/issues/9)
* Reduce `Max (0-1) 0` to `0` [#10](https://github.com/clash-lang/ghc-typelits-extra/issues/10)
* Reduce `Min (0-1) 0` to `0 - 1` [#10](https://github.com/clash-lang/ghc-typelits-extra/issues/10)
* Fixes bugs:
  * Solver turns LCM into GCD [#8](https://github.com/clash-lang/ghc-typelits-extra/issues/8)
  * Solver turns Max into Min

## 0.2.2 *January 15th 2017*
* Reduce `Min n (n+1)` to `n`
* Reduce `Max n (n+1)` to `n+1`
* Reduce cases like `1 <=? Div 18 6` to `True`
* Add a type-level division that rounds up: `type DivRU n d = Div (n + (d - 1)) d`
* Add a type-level `divMod` : `DivMod :: Nat -> Nat -> '(Nat, Nat)`

## 0.2.1 *September 29th 2016*
* Reduce `Max n n` to `n`
* Reduce `Min n n` to `n`

## 0.2 *August 19th 2016*
* New type-level operations:
  * `Max`: type-level `max`
  * `Min`: type-level `min`
  * `Div`: type-level `div`
  * `Mod`: type-level `mod`
  * `FLog`: floor of logBase
  * `Log`: exact integer logBase (i.e. where `floor (logBase b x) ~ ceiling (logBase b x)` holds)
  * `LCM`: type-level `lcm`
* Fixes bugs:
  * `CLog b 1` doesn't reduce to `0`

## 0.1.3 *July 19th 2016*
* Fixes bugs:
  * Rounding error in `CLog` calculation

## 0.1.2 *July 8th 2016*
* Solve KnownNat constraints over CLog and GCD, i.e., KnownNat (CLog 2 4)

## 0.1.1 *January 20th 2016*
* Compile on GHC 8.0+

## 0.1 *October 21st 2015*
* Initial release
