# [next](https://github.com/haskell-nix/hnix-store/compare/aterm-0.1.0.0...master) 2026-MM-DD

* Additions:
   * `inputAddressedDerivation`, in the new module `System.Nix.Derivation.OutputPath`, which computes the output paths of an input-addressed derivation. It only supports store paths as inputs, because outputs of other derivations would require reading those derivations.
   * `parseDerivation` and `buildDerivation`, which support inputs that are outputs of dynamic derivations.
     Derivations with such inputs are written as `DrvWithVersion("xp-dyn-drv",...)`, other derivations as `Derive(...)`. `parseDerivation` reads both.
   * Tests against upstream Nix's ATerm test data

* Changes:
   * `parseTraditionalDerivation` and `buildTraditionalDerivation` are deprecated. Use `parseDerivation` and `buildDerivation` instead.
   * A fixed output's hash is written in base 16, and read in base 16, Nix's base 32 or base 64.
     Before, only Nix's base 32 was supported, so fixed-output derivations written by Nix didn't parse.

# Version 0.1.0.0 (2026-10-21)
* Forked from [nix-derivation-1.1.3](https://hackage.haskell.org/package/nix-derivation)
* Merged with derivation types of `hnix-store-core`

---

`hnix-store-aterm` uses [PVP Versioning][1].

[1]: https://pvp.haskell.org
