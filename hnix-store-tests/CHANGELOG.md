# [next](https://github.com/haskell-nix/hnix-store/compare/test-0.2.0.0...master) 2026-MM-DD

* Changes:
   * The `Arbitrary` instance of `StorePathName` also generates names with a leading dot

# [0.2.0.0](https://github.com/haskell-nix/hnix-store/compare/test-0.1.0.0...tests-0.2.0.0) 2026-10-21

* Additions:
   * `Arbitrary` instance for `SingleDerivedPath`
   * `Arbitrary` instance for `RealisationWithId`

* Changes:
   * Updated `Arbitrary` instances to match new type definitions for
     - `BuildTraceKey`
     - `Realisation`
     - `BuildResult`
     - `BuildSuccess`
     - `BuildFailure`

# 0.1.0.0 2024-07-31

* Initial release

---

`hnix-store-tests` uses [PVP Versioning][1].

[1]: https://pvp.haskell.org
