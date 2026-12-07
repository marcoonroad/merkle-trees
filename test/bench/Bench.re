/* merkle-trees micro-benchmark (Termux port)

   TERMUX PORT NOTE: upstream uses `core_bench`, which cannot be compiled in
   this Termux environment. This is a plain timing harness using stdlib
   `Sys.time`, kept so the bench target still builds and runs.
 */

open Printf;

module MakeBench = (Hash: Support.IHash) => {
  module M = MerkleTrees.Make(Hash);

  let run = height => {
    let length = 1 lsl height;
    let leaves = Support.PRNG.list_of_random_256_bits(length);
    let t0 = Sys.time();
    let tree = M.tree(leaves);
    let root = M.root(tree);
    let index = Support.PRNG.random_int(length);
    let leaf = List.nth(leaves, index);
    let path = M.path(~tree, ~leaf);
    let ok = M.verify(~root, ~leaf, ~path);
    let t1 = Sys.time();
    printf(
      "  merkle-trees (%s / h=%d n=%d) verify=%b time=%.3fs\n%!",
      Hash.name,
      height,
      length,
      ok,
      t1 -. t0,
    );
  };
};

module SHA256Bench = MakeBench(Support.SHA256);
module Blake2BBench = MakeBench(Support.Blake2B);

let () = {
  printf(
    "merkle-trees bench (Termux port: Sys.time timing, no core_bench)\n%!",
  );
  List.iter(h => SHA256Bench.run(h), [3, 5, 10]);
  List.iter(h => Blake2BBench.run(h), [3, 5, 10]);
  printf("done\n%!");
};
