/*!
 * browser.js
 *
 * Human-readable JavaScript transpilation of the ReasonML sources found at:
 *   ./lib/Helpers.re
 *   ./lib/MerkleTrees.re
 *
 * This is a single-file, browser-context build. No minification is applied
 * and variable names are kept descriptive, so the file stays close to the
 * original ReasonML structure.
 *
 * ASYNC HASH FUNCTION
 * -------------------
 * The hash function is expected to be asynchronous (returns a Promise), so
 * that it can be backed by the DOM Crypto API (`crypto.subtle.digest`) without
 * blocking the UI thread. Every function that touches the hash is therefore
 * `async` and returns a Promise.
 *
 *   const MerkleTree = await MerkleTrees.make({
 *     digest: async (message) => {
 *       const buf = await crypto.subtle.digest('SHA-256', new TextEncoder().encode(message));
 *       return Array.from(new Uint8Array(buf))
 *         .map(b => String.fromCharCode(b)).join('');
 *     },
 *   });
 *   const tree = await MerkleTree.tree(["leaf one", "leaf two"]);
 *   const root = MerkleTree.root(tree);                      // sync (property access)
 *   const path = await MerkleTree.path({tree: tree, leaf: "leaf one"});
 *   const ok = await MerkleTree.verify({root: root, leaf: "leaf one", path: path});
 *
 * Recommended digest sizes are at least 256 bits.
 */

(function (global) {
  "use strict";

  // ---------------------------------------------------------------------------
  // Helpers module (transpiled from ./lib/Helpers.re)
  //
  // module List = {
  //   let init = (~f, ~len) => { ... }
  // };
  // ---------------------------------------------------------------------------

  const Helpers = {
    List: {
      // Builds the list [f(0), f(1), ..., f(len - 1)] by walking backwards
      // from `len` and prepending each newly computed element.
      //
      // The labeled arguments ~f and ~len of ReasonML are passed as a single
      // options object here. `f` may be asynchronous; each call is awaited so
      // the resulting list contains resolved values (not promises).
      init: async function (params) {
        const f = params.f;
        const len = params.len;

        const loop = async function (index, buffer) {
          if (index <= 0) {
            return buffer;
          } else {
            const nodeIndex = index - 1;
            const newBuffer = [await f(nodeIndex), ...buffer];
            return loop(nodeIndex, newBuffer);
          }
        };

        return loop(len, []);
      },
    },
  };

  // ---------------------------------------------------------------------------
  // MerkleTrees module (transpiled from ./lib/MerkleTrees.re)
  //
  // The ReasonML module types IMerkleTree, IHash and ITreeBuilder are
  // compile-time constructs; they have no runtime representation here.
  // ---------------------------------------------------------------------------

  const MerkleTrees = {
    Helpers: Helpers,

    // make: IHash => IMerkleTree
    //
    // The functor equivalent. Given a hash module exposing
    // `digest(string): Promise<string>`, returns a concrete merkle tree
    // implementation whose hash-dependent operations are async.
    make: async function (Hash) {
      const digest = Hash.digest;

      // The null hash stands in for missing siblings. It has the same length
      // as a real digest and is filled with zero bytes.
      // ReasonML: String.make(_HASH_LENGTH) @@ Char.chr(0)
      const sample = await digest("Hello, World!");
      const hashLength = sample.length;
      const nullHash = "\0".repeat(hashLength);

      // hashLeaf: string => Promise<string>
      // Hashes a single leaf as digest(digest(leaf) ++ digest(digest(leaf))).
      const hashLeaf = async function (leaf) {
        const image1 = await digest(leaf);
        const image2 = await digest(image1);
        const image3 = image1 + image2;
        const image4 = await digest(image3);
        return image4;
      };

      // hashNode: (string, string) => Promise<string>
      // Hashes an inner node. Siblings are ordered canonically (smallest
      // first) so that swapping left and right yields the same hash.
      // ReasonML min/max on strings is lexicographic, same as JS < and >.
      const hashNode = async function (left, right) {
        const first = left < right ? left : right;
        const second = left > right ? left : right;
        return await digest(first + second);
      };

      // getNth: (list(string), int) => string
      // Returns list[index], or the null hash when the index is out of bounds.
      // ReasonML List.nth raises Not_found, which is caught and mapped to the
      // null hash. No digest call here, so synchronous.
      const getNth = function (list, index) {
        if (index < 0 || index >= list.length) {
          return nullHash;
        }
        return list[index];
      };

      // boot: (list(string), int) => Promise<string>
      // Computes one parent level: parent[idx] = hash_node(list[2*idx], list[2*idx+1]).
      const boot = async function (list, idx) {
        const first = getNth(list, idx * 2);
        const second = getNth(list, idx * 2 + 1);
        return await hashNode(first, second);
      };

      // merkle: list(string) => Promise<list(string)>
      // Repeatedly builds parent levels until a single element (the root)
      // remains. ReasonML integer division `len / 2` is rendered as
      // Math.floor(len / 2).
      const merkle = async function (list) {
        const len = list.length;

        if (len <= 1) {
          return list;
        } else if (len % 2 === 0) {
          return await merkle(
            await Helpers.List.init({
              f: boot.bind(null, list),
              len: Math.floor(len / 2),
            })
          );
        } else {
          return await merkle(
            await Helpers.List.init({
              f: boot.bind(null, list),
              len: Math.floor(len / 2) + 1,
            })
          );
        }
      };

      // computeRoot: list(string) => Promise<string>
      const computeRoot = async function (nodes) {
        if (nodes.length === 0) {
          return await digest("");
        } else if (nodes.length === 1) {
          return await digest(nodes[0]);
        } else {
          const merkled = await merkle(nodes);
          return await digest(merkled[0]);
        }
      };

      // tree: list(string) => Promise<{leaves: list(string), root: string}>
      const tree = async function (values) {
        const leaves = [];
        for (const value of values) {
          leaves.push(await hashLeaf(value));
        }
        const root = await computeRoot(leaves);
        return { leaves: leaves, root: root };
      };

      // root: tree => string
      // Pure property access; no hash call, so synchronous.
      const root = function (merkleTree) {
        return merkleTree.root;
      };

      // findPosition: (string, int, list(string)) => int
      // Returns the index of `value` inside `list`; throws if absent.
      // ReasonML: failwith("Not found!")
      // String comparison only; no digest call, so synchronous.
      const findPosition = function (value, counter, list) {
        if (list.length === 0) {
          throw new Error("Not found!");
        } else {
          const head = list[0];
          const tail = list.slice(1);
          if (value === head) {
            return counter;
          } else {
            return findPosition(value, counter + 1, tail);
          }
        }
      };

      // computePath: (list(string), int, list(string)) => Promise<list(string)>
      // Walks from the leaf level up to the root, collecting the sibling of
      // each node on the path. The result is the authentication path ordered
      // from leaf level to root level.
      const computePath = async function (path, index, list) {
        if (list.length === 0) {
          return path;
        } else if (list.length === 1) {
          return path.slice().reverse();
        } else {
          const length = list.length;
          const siblingIndex =
            index % 2 === 0 ? index + 1 : index - 1;
          const parentLength =
            length % 2 === 0
              ? Math.floor(length / 2)
              : Math.floor(length / 2) + 1;
          const sibling = getNth(list, siblingIndex);
          const pathSoFar = [sibling, ...path];
          const parentLevel = await Helpers.List.init({
            f: boot.bind(null, list),
            len: parentLength,
          });
          // ReasonML `index / 2` is integer division.
          return await computePath(pathSoFar, Math.floor(index / 2), parentLevel);
        }
      };

      // path: (~tree: tree, ~leaf: string) => Promise<list(string)>
      const path = async function (params) {
        const merkleTree = params.tree;
        const leaf = params.leaf;
        const leaves = merkleTree.leaves;
        const image = await hashLeaf(leaf);
        const index = findPosition(image, 0, leaves);
        return await computePath([], index, leaves);
      };

      // verify: (~root: string, ~leaf: string, ~path: list(string)) => Promise<bool>
      const verify = async function (params) {
        const expectedRoot = params.root;
        const leaf = params.leaf;
        const authenticationPath = params.path;
        const image = await hashLeaf(leaf);
        // List.fold_left(__hash_node, image, path)
        // Sequential async reduction: each sibling is folded in one at a time.
        let traversal = image;
        for (const sibling of authenticationPath) {
          traversal = await hashNode(traversal, sibling);
        }
        const computedRoot = await digest(traversal);
        return expectedRoot === computedRoot;
      };

      return {
        tree: tree,
        root: root,
        path: path,
        verify: verify,
      };
    },
  };

  // ---------------------------------------------------------------------------
  // Convenience adapter for the DOM Web Crypto API (SHA-256).
  //
  // crypto.subtle.digest returns an ArrayBuffer; this helper converts it to a
  // binary (latin-1) string so it matches the string-based digest contract used
  // throughout this module.
  // ---------------------------------------------------------------------------

  MerkleTrees.createSHA256 = async function () {
    const subtle = global.crypto && global.crypto.subtle;
    if (!subtle) {
      throw new Error("Web Crypto API (crypto.subtle) is not available in this environment.");
    }

    return {
      name: "SHA-256",
      digest: async function (message) {
        const encoder = new TextEncoder();
        const data = encoder.encode(message);
        const hashBuffer = await subtle.digest("SHA-256", data);
        const bytes = new Uint8Array(hashBuffer);
        let binary = "";
        for (let i = 0; i < bytes.length; i++) {
          binary += String.fromCharCode(bytes[i]);
        }
        return binary;
      },
    };
  };

  // ---------------------------------------------------------------------------
  // Export in browser context (window.MerkleTrees). A CommonJS export is also
  // provided so the file can be required by Node-like bundlers.
  // ---------------------------------------------------------------------------

  if (typeof module !== "undefined" && module.exports) {
    module.exports = MerkleTrees;
  } else {
    global.MerkleTrees = MerkleTrees;
  }
})(this);
