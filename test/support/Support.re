/* helper library for test suite

   TERMUX PORT NOTE:
   The upstream project relies on `nocrypto` (hashing + CSPRNG) and `core_bench`,
   neither of which can be compiled in this Termux environment (opam's build
   sandbox fails on `nocrypto`'s `unix.cmxs` dynlink and on `core_unix`).
   This file is a minimal port that keeps the same public interface
   (`IHash`, `IPRNG`, `MerkleTree`) using:
     - `digestif` (pure OCaml, already available via opam) for SHA-256 / Blake2B
     - stdlib `Random`/`Bytes` for the test PRNG
 */

module type IHash = {
  let name: string;
  let digest: string => string;
};

module SHA256: IHash = {
  let name = "SHA256";
  let digest = message => {
    let t = Digestif.SHA256.digest_string(message);
    Digestif.SHA256.to_raw_string(t);
  };
};

module Blake2B: IHash = {
  let name = "Blake2B";
  let digest = message => {
    let t = Digestif.BLAKE2B.digest_string(message);
    Digestif.BLAKE2B.to_raw_string(t);
  };
};

module type IPRNG = {
  let random_256_bits: unit => string;
  let random_int: int => int;
  let list_of_random_256_bits: int => list(string);
  let random_different_256_bits: string => string;
};

module PRNG: IPRNG = {
  /* 256 bits of randomness from stdlib Random (sufficient for the
     determinism properties under test; not cryptographic) */
  let random_256_bits = () => {
    let rec fill = (b, i) =>
      if (i < 32) {
        Bytes.set(b, i, Char.chr(Random.int(256)));
        fill(b, i + 1);
      } else {
        ();
      };
    let b = Bytes.create(32);
    fill(b, 0);
    Bytes.to_string(b);
  };

  let rec random_different_256_bits = random => {
    let fresh_random = random_256_bits();
    if (fresh_random == random) {
      random_different_256_bits(random);
    } else {
      fresh_random;
    };
  };

  let random_int = limit => {
    Random.int(limit);
  };

  let __random = _ => {
    random_256_bits();
  };

  let list_of_random_256_bits = length => {
    MerkleTrees.Helpers.List.init(~len=length, ~f=__random);
  };
};

module MerkleTree = MerkleTrees.Make(SHA256);
