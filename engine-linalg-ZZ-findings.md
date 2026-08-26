# Engine linear algebra for `ZZ`: findings

*Written by Claude (Opus 5) at Doug Torrance's request, 2026-08-25.*

Investigating the one-line change

```diff
 initializeEngineLinearAlgebra QQ
+initializeEngineLinearAlgebra ZZ
```

at `M2/Macaulay2/m2/quotring.m2:158`.

All measurements below were taken with an autotools build of
`1.26.06-92-ge649ada912-dirty` on x86_64 Ubuntu 24.04, with that one line
applied. Timings are `first timing`; memory is `Maximum resident set size`
from `/usr/bin/time -v` on the whole `M2 --script` run.

**Bottom line.** `rank` and `det` over `ZZ` do get much faster on dense
matrices, and the answers are correct. But the flag is an all-or-nothing
switch that also redirects `inverse`, and the engine has no `inverse` for
plain `ZZ` — so `inverse` over `ZZ` breaks outright, including in a
distributed package. There is also a real slowdown/memory regression on
sparse matrices. The change is not viable as written.

Three ways forward are in [§7](#7-options); the recommended one replaces the
boolean flag with per-operation ring hooks, which is both the smaller
behavioural change and the one that lands the ZZ speedup without any engine
work. Suggested implementation order in [§8](#8-suggested-implementation-order).

---

## Status

Sections 1–6 describe the tree as it stood at `e649ada912` plus the original
one-line change; read them as the investigation, not as the code today. §7
records the design decisions and the measurements behind them, §8 tracks
progress.

Four commits have landed on this branch:

| | |
| --- | --- |
| `b36864cdda`, `452986136a` | drop the dead names and the unreached closures ([#4667](https://github.com/Macaulay2/M2/pull/4667)) |
| `10ebdf3e8d` | `hasEngineLinearAlgebra` rebased on `lookup` over the ring's parent chain (§7.1) |
| `4d2d41ae3f` | `determinant`/`trace` cleanup, `Strategy` honored, per-ring `determinant` hook, `ZZ.determinant` |

Which means, against the original plan in §8: PR 1 done, PR 2 done, PR 3
done for `determinant`, PR 4 done for `ZZ.determinant`.

**What is left.** In rough order:

1. `rank Matrix` on the hook, and `ZZ.rank` — this is where most of the
   remaining speedup is (§4), and unlike `determinant` it *does* need a
   heuristic (§7.4).
2. `inverse Matrix` on the hook, with the two-sided invertibility check
   (§7.3) which also fixes [#4506](https://github.com/Macaulay2/M2/issues/4506).
3. Engine `inverse` for `DMatZZGMP`, then `ZZ.inverse` (§8, PR 5).
4. A memory guard on the dense conversion — 48 bytes per cell, so 1.1 GB at
   n = 5000 (§7.4). Not a time problem for `determinant`, so it did not block
   the work above, but it is a real unguarded allocation.
5. `MutableMatrix` dispatches on a *third* criterion, `isField ring M`, which
   now disagrees with the hooks in both directions (§9). Unifying it also
   opens up `GF`, where the engine support already works and only the `Matrix`
   path fails to use it.

**Two open issues found along the way.**

* [#4506](https://github.com/Macaulay2/M2/issues/4506) — `inverse` of a
  non-square matrix returns a matrix instead of erroring. Reproduced: a wide
  2×3 over `QQ[x,y]` or `ZZ` returns a 3×2 *right* inverse (`m*n == id` on the
  target, not on the source). Tall matrices error only by accident, because
  `m*X = I` has no solution. Engine rings escaped it because `basicInverse`
  carried a squareness check. Verified fix in §7.3.
* [#4556](https://github.com/Macaulay2/M2/issues/4556) — `inverse` of a
  singular matrix over `RR`/`CC` returns the zero matrix. Engine-side, in the
  same function's blast radius; the §7.3 check will not catch it, since that
  path goes through the ring's own hook.

**Regressions that were hit and fixed during the work**, recorded because any
future change to this dispatch can reintroduce them:

* `inverse` and `det` over `RR`/`CC` broke in an intermediate draft. Those
  rings had reached the old predicate through its `instance(R, InexactField)`
  clause and never called `initializeEngineLinearAlgebra`, so they had no
  per-ring key. Fixed by installing on `InexactNumber'` (§7.1) — measured
  before the fix: `inverse` errored where it should return
  `{{-2.25,1.25},{1.75,-.75}}`, and a 40×40 `RR` determinant that had been
  instant did not finish in 2 minutes on the `exteriorPower` fallback.
* Non-free `inverse` over engine rings broke in the same draft. The original
  code used `isBasicMatrix m` as a branch *selector* — non-basic goes to the
  fallback — not as a precondition. Dispatching on the ring key alone routes
  subquotient matrices into the engine, which then rejects them.

---
## 1. What the flag actually gates

`initializeEngineLinearAlgebra` (`M2/Macaulay2/m2/quotring.m2:111-136`) sets
four things on the ring, but only one of them is ever read:

| Set at | Key | Read by |
| --- | --- | --- |
| `quotring.m2:113` | `R#"EngineLinearAlgebra"` | `enginering.m2:24` |
| `quotring.m2:114` | `R.determinant` | nothing |
| `quotring.m2:121` | `R.inverse` | nothing |
| `quotring.m2:127` | `R#"solveLinear"` | nothing |

`hasEngineLinearAlgebra` (`M2/Macaulay2/m2/enginering.m2:24`) is consulted at
exactly three places in the whole tree:

| Call site | Engine path taken | Fallback it replaces |
| --- | --- | --- |
| `inverse Matrix`, `matrix1.m2:626` | `basicInverse` → `rawLinAlgInverse` | `quotientRemainder(id_(target m), m)` |
| `rank Matrix`, `matrix1.m2:674` | `basicRank` → `rawLinAlgRank` | `rank image f` |
| `determinant Matrix`, `multilin.m2:188` | `basicDet` → `rawLinAlgDeterminant` | `(exteriorPower(numgens source f, f, opts))_(0,0)` |

So the entire blast radius of the change is `rank`, `det`, `inverse`.

Two things that look like they should be affected but are not:

* **`solve`** — `solve(Matrix,Matrix)` short-circuits to `b // A` whenever
  `ultimate(coefficientRing, ring A) === ZZ` (`mutablemat.m2:237`), before
  ever reaching the engine, and never consults the flag. Unchanged.
* **`nullSpace`** — only defined on `MutableMatrix`
  (`mutablemat.m2:335-336`) and not gated by the flag. Unchanged (still
  throws for `ZZ`, as before).

## 2. Why `ZZ` was left out in 2014

This was deliberate, not an oversight. `M2/Macaulay2/packages/EngineTests/LinearAlgebra.Test.Base.m2:518`:

```m2
-- ZZ linear algebra needs to take into account that solutions are over ZZ
assert not hasEngineLinearAlgebra ZZ;
```

That assert landed in `b268ecc1c4` (2014-03-26), the same day as
`2d6a93fc5c` ("More test changes.  Also: engine linalg will be used for
arith over QQ"), which is the commit that added
`initializeEngineLinearAlgebra QQ`. ZZ was considered alongside QQ and
excluded.

The reason is visible in `M2/Macaulay2/e/basic-mutable-matrices/mat-linalg.hpp`.
For plain `ZZ` — `globalZZ`, whose dense mutable matrices are
`DMat<M2::ARingZZGMP>` (`basic-mutable-matrices/mat.cpp:37`) — only two of
the routines exist:

| Routine | Line | Status |
| --- | --- | --- |
| `rank` | 739 | `fmpz_mat_rank` |
| `determinant` | 745 | `fmpz_mat_det` |
| `LU` | 642 | `throw exc::engine_error("not implemented")` |
| `rankProfile` | 651 | `throw` |
| `inverse` | 659 | `throw` |
| `nullSpace` | 667 | `throw` |
| `solveLinear` | 675 | `throw` |
| `solveInvertible` | 684 | `throw` |

The ZZ-correct versions were only ever written for `ZZFlint`
(`DMatZZ`), where `inverse` (:770) and `solveLinear` (:792) run
`fmpz_mat_inv` / `fmpz_mat_solve` and then check
`fmpz_is_pm1(&den.value())` before reporting success. That denominator
check *is* the "solutions are over ZZ" concern from the 2014 comment. Plain
`ZZ` never got it.

Consistent with this, the exploratory `TEST` block in
`EngineTests/LinearAlgebra.Test.Driver.m2:23` writes
`hasEngineLinearAlgebra(ZZ)` bare, without `assert`, while the lines around
it for `ZZFlint`, `QQ` and `ZZp` are all asserted.

## 3. Blocking problem: `inverse` over `ZZ`

`inverse Matrix` checks the flag before anything else, so it now reaches the
throwing stub instead of the `quotientRemainder` fallback that correctly
inverts unimodular integer matrices:

```
i1 : inverse matrix{{1,0},{0,1}}
quotring.m2:149:33:(1):[11]: error: 'invert' not implemented for this kind of matrix over this ring
```

This is not hypothetical — it breaks a distributed package.
`AbstractToricVarieties.m2:31-38` inverts a ZZ matrix it has just checked is
unimodular:

```m2
if not abs det A_bas == 1 then error "I thought this would be invertible over ZZ...";
B := inverse(A_bas);
```

and so:

```
i1 : needsPackage "AbstractToricVarieties"; liftPicToCDiv toricProjectiveSpace 2
quotring.m2:149:33:(1):[12]: error: 'invert' not implemented for this kind of matrix over this ring
AbstractToricVarieties.m2:37:18:(2):[7]: --back trace--
```

Note the shape of the failure: the package's own guard (`abs det A_bas == 1`)
passes because `det` now works *better*, and then `inverse` on the very same
matrix fails. Any code that follows that idiom is affected.

## 4. Performance

### The win (dense)

Real, and large. Random square matrices over `ZZ`:

| | new (flint) | old |
| --- | --- | --- |
| `rank`, n=40, `Height => 100` | 0.00057 s | 0.49 s |
| `det`, n=40, `Height => 100` | 0.00079 s | 0.0084 s |
| `rank`, n=100, `Height => 100` | 0.0006 s | did not finish in 2 min |

The n=100 `rank` case is the headline: `rank image f` over `ZZ` computes a
Groebner basis / Hermite form and suffers coefficient explosion, while
`fmpz_mat_rank` is multimodular.

### The loss (sparse)

`basicRank`/`basicDet`/`basicInverse` all begin with
`mutableMatrix(f, Dense => true)` (`quotring.m2:139-155`). That is O(n²)
`mpz_t` cells, plus a second O(n²) `fmpz_mat` copy inside the flint
wrapper — regardless of how sparse `f` is. Meanwhile the old `rank image f`
path is very fast on structured sparse input.

| | new | old | baseline (build matrix only) |
| --- | --- | --- | --- |
| `rank id_(ZZ^5000)` | 2.56 s, 1.76 GB | 0.0011 s, 200 MB | 200 MB |
| `rank` 3000×3000 sparse bidiagonal | 0.82 s, 2.69 GB | 0.0071 s, 2.11 GB | 2.11 GB |

So ~2300× slower and +1.5 GB on the 5000×5000 identity. Large sparse
integer matrices are common in M2 (presentations, boundary maps, `syz`
output), so this is not an exotic case.

**But see §7.4**, which measures this properly and reaches a different
conclusion than the density guard proposed here. In short: flint is
density-blind, the conversion costs memory rather than time (48 bytes/cell),
and the whole gap is on the fallback side — so `determinant` needs no guard at
all, while `rank` needs a one-sided one. §5.2's "shared guard for both rings"
suggestion is superseded.

### Not interruptible

The flint calls do not poll M2's interrupt flag, so a long `det` cannot be
interrupted. With `alarm 2` armed before an 800×800 `Height => 10^20`
determinant, control did not return for **11 s** — the full length of the
computation. The old Bareiss path, on a 120×120 `Height => 10^20` matrix
that takes 4.65 s to complete, returned after **3 s** under the same
`alarm 2`. So this is a genuine regression, not a pre-existing limitation.

For scale: `det` of a 1500×1500 `Height => 10^20` matrix takes ~90 s, all of
it uninterruptible.

### Correctness spot checks

All fine — no problems found here.

```
rank map(ZZ^0, ZZ^5, 0)      => 0
rank map(ZZ^5, ZZ^0, 0)      => 0
det matrix(ZZ,{})            => 1
det matrix{{7}}              => 7
det matrix{{10^40,1},{1,10^40}} => 10^80 - 1   (exact)
```

## 5. Pre-existing warts this change exposes

These are all *already true for `QQ`*; the change propagates them to `ZZ`,
where they matter more because integer matrices are more common.

### 5.1 `determinant` silently drops its options

`determinant Matrix` (`multilin.m2:187-193`) is declared
`opts -> f -> ...`, but the engine branch calls `basicDet f` and never
looks at `opts`; only the fallback branch passes `opts` on to
`exteriorPower`. So over any ring with the flag set, `Strategy` is ignored
without a word:

```
det(matrix{{1_QQ,2},{3,4}}, Strategy => Cofactor)   -- Strategy ignored today
det(matrix{{1,2},{3,4}},    Strategy => Cofactor)   -- ignored after the change
```

The answer is still right, so this is silent rather than wrong. But
`Macaulay2Doc/functions/det-doc.m2:34-43` documents `Strategy` as
user-selectable and documents Bareiss as the default over a domain — which
is exactly `ZZ`. At minimum the docs need a caveat; better, the engine
branch should be skipped when the user passes an explicit `Strategy`.

### 5.2 The dense conversion penalty already applies to `QQ`

Same code path, same result:

| | engine | `rank image` |
| --- | --- | --- |
| `rank id_(QQ^2000)` | 0.68 s | 0.0014 s |

This section originally proposed a shared density/size guard in front of
`mutableMatrix(f, Dense => true)`. §7.4 supersedes it: the measurement shows
`determinant` never wants the fallback on any ring, so the guard is only about
bounding the O(n²) allocation, and only `rank` needs a content test.

### 5.3 Unreached code

Two different things here, and only one of them is genuinely deletable.

**`R.determinant`, `R.inverse`, `R#"solveLinear"`** — `quotring.m2:114-135`,
22 lines. Written by `initializeEngineLinearAlgebra` and read by nothing.

The evidence, since "not exported" on its own proves nothing — a hash key
can be reached without ever appearing as `.determinant` in a grep:

* No `.determinant`, `?determinant`, `#"determinant"`, `.inverse`,
  `?inverse` or `solveLinear` read anywhere in `.m2`, `.d` or `.dd`. The
  only hits are the assignments themselves, unrelated `cache.inverse` uses
  on `RingMap`/`Matrix`/`SheafMap`, and
  `OMSEvaluators#"linalg1"#"determinant"` in `OpenMath/cds/linalg1.m2`
  (which just calls `det`).
* No `symbol determinant`, `global determinant` or `(symbol inverse)` used
  as a hash key anywhere.
* The two `#?inverse` hits — `GradedLieAlgebras.m2:621` and `:3879` — are
  on `VectorSpace` objects storing a `{f, A}` pair, not on rings.
* The interpreter *does* reach into ring hash tables for dispatch, so this
  was the real thing to rule out: `x^-1` looks up the `InverseMethod` key
  (`d/binding.d:405`, `d/actors.d:606` and `:650`), and rings do set it —
  `ZZ.InverseMethod`, `QQ.InverseMethod`, `CC.InverseMethod`,
  `Matrix.InverseMethod`. But the key is `InverseMethod`, not `inverse`.
  Grepping `.d`/`.dd` for `determinant` and `solveLinear` returns nothing
  at all, so no interpreter path reaches these three.

So they are unreached — but see **option (c) in §7**: the reason they are
unreached is that the *dispatch* was never written, and writing it is a
better outcome than deleting them. Under (c), `R.determinant` and
`R.inverse` become live and are the mechanism that fixes the all-or-nothing
problem. Only `R#"solveLinear"` stays unreachable in every scenario, because
`solve(MutableMatrix,MutableMatrix)` refuses non-fields (`mutablemat.m2:215`)
and `solve(Matrix,Matrix)` short-circuits `ZZ` to `b // A`
(`mutablemat.m2:237`) — no caller asks a ring for a solve hook.

**`basicKernel`, `basicSolve`, `basicRankProfile`** — declared in the
`setupMethods` list at `methods.m2:284` but never given a single method
definition anywhere in the tree. Three method objects that can only ever
produce "no method for ...". Not in `exports.m2`, not documented under
`Macaulay2Doc/`, not referenced by `EngineTests`. These are dead under every
option below; either implement or delete.

### 5.4 Smaller things in the same block

* `R.inverse` and `R#"solveLinear"` both do `R := ring A` inside the
  closure, shadowing the `R` they were installed on. Harmless only because
  the code is unreached.
* `R.determinant` uses `new R from rawLinAlgDeterminant raw m` while the
  live `basicDet` uses `promote(rawLinAlgDeterminant raw m, ring f)` — with
  the comment "use promote to work with real and complex fields". The
  unreached version is the buggy one; `new R from` will be wrong for
  `RR`/`CC`.

  Both of these are arguments for pointing the hooks at the `basic*` methods
  rather than reviving these bodies (§7): the bug and the shadowing get
  deleted rather than repaired, since the bodies are duplicates of `basic*`
  in the first place.
* `hasEngineLinearAlgebra` returns true for *every* `InexactField`
  unconditionally (`enginering.m2:24`), independent of the hash key. Worth
  knowing when reasoning about which rings take the engine branch.

### 5.5 `determinant Matrix`'s guard checks everything twice

`multilin.m2:183-192` as it stands:

```m2
determinant Matrix := RingElement => opts -> f -> (
     if rank source f != rank target f
     or not isFreeModule source f
     or not isFreeModule target f
     then error "expected a square matrix";
     if hasEngineLinearAlgebra ring f and isBasicMatrix f and numRows f === numColumns f then
       basicDet f
     else
       (exteriorPower(numgens source f, f, opts))_(0,0))
```

Both extra conjuncts in the second test are **unconditionally true** wherever
they are evaluated, so the condition reduces to `hasEngineLinearAlgebra ring f`
alone:

* `isBasicMatrix f` is *defined* as
  `isFreeModule source f and isFreeModule target f` (`quotring.m2:138`), and
  the guard already errored unless both are free.
* `numRows f === numColumns f` follows as well.
  `numRows Matrix := M -> numgens cover target M` (`matrix.m2:587`) and
  `cover Module` returns `M` itself when there are no generators and no
  relations (`modules.m2:410-413`) — exactly the free case — while
  `rank Module` short-circuits to `numgens M` for free modules
  (`modules.m2:389`). So past the guard `rank source f == numColumns f` and
  `rank target f == numRows f`, and the guard established that the two ranks
  are equal.

`trace Matrix` (`multilin.m2:175-180`) carries the identical guard and is
worse: it calls `rank source f` a second time in its body, where
`numColumns f` would do.

Secondary point, about ordering rather than redundancy: `rank source f` is
evaluated *before* `isFreeModule source f`, and `rank Module` on a non-free
module does real work — Groebner bases over a field or `ZZ`, `dim M` and
`degree M` via Hilbert series over a polynomial ring (`modules.m2:390-404`) —
only to error out immediately afterwards. Measured on
`id_(coker random(R^2, R^{5:-2}))` over `QQ[x_1..x_7]`: 0.53 ms for the two
`rank` calls versus 0.007 ms for `isFreeModule` plus `numRows`/`numColumns`.
Real but tiny, and error-path only — for free modules `rank` *is* `numgens`,
so the happy path is unaffected. Treat the reorder as cleanliness, not a
performance fix.

An earlier draft of this section also claimed the reorder gives a clearer
error message, on the theory that `rank` might itself throw on an exotic
module. That does not hold up — I went looking and could not produce such a
case. `rank` on a non-free module returns odd-but-valid values rather than
failing: `rank (coker matrix{{x}})` over `QQ[x]/(x^2)` is `1/2`, and over
`QQ[u,v]/(u*v)` likewise. So the reorder is a cheaper error path, not a
clearer one.

Combining this with §5.1:

```m2
determinant Matrix := RingElement => opts -> f -> (
    if not isFreeModule source f or not isFreeModule target f
    or numColumns f != numRows f
    then error "expected a square matrix";
    if opts.Strategy === null and (ring f).?determinant
    then (ring f).determinant f
    else (exteriorPower(numgens source f, f, opts))_(0,0))
```

### 5.6 Why the `isFreeModule` test must stay

The redundancy in §5.5 is in the *duplication*, not in the test itself. It
would be a mistake to simplify the guard down to a rank or size comparison
and drop the freeness requirement, so it is worth recording why the ban on
non-free modules exists. There is no stated reason anywhere — the guard is
in Dan Grayson's initial revision, `647f7532b3` (1997-08-07), and has not
been touched since — but it is easy to reconstruct, and it is not paranoia.

**The determinant of a map between subquotients is not well defined.** The
underlying matrix is only determined up to the relations, and the determinant
of a representative changes with the representative. Over `S = QQ[x,y]` with
`M = coker matrix{{x,y},{y,x}}`:

```
A = | x  0 |   as written              det A = x*y
    | 0  y |
B = | 0  0 |   M2's reduction of A     det B = 0
    | -y y |
map(M,M,A) == map(M,M,B)   =>   true
```

Same map `M -> M`, two determinants. There is nothing for `det` to return.

**The implementation agrees.** The formula
`(exteriorPower(numgens source f, f, opts))_(0,0)` is a determinant only when
`exteriorPower(n, source f)` is free of rank 1 for `n = numgens source f` —
that is, exactly when the source is free of rank `n`. For that same non-free
`M`, `exteriorPower(2, f)` has source and target
`cokernel matrix{{-y, x, -x, y}}`, not `S^1`, so `_(0,0)` would be pulling an
entry out of a map between subquotients and calling it a scalar. And
`numgens` is a property of the presentation rather than the module: an
isomorphic presentation of the same module gave `n = 3` instead of `2`.

So the guard converts a silently meaningless answer into a clear error.

Note that `isFreeModule` is the *only* thing blocking this — a rank-based or
size-based test would not, since `rank` is perfectly happy on a non-free
module (§5.5). Anyone who genuinely wants the representative's determinant
can ask for it explicitly with `det matrix f`.

## 6. Test that must change

`EngineTests/LinearAlgebra.Test.Base.m2:519` asserts the opposite of the
change and will fail:

```m2
assert not hasEngineLinearAlgebra ZZ;
```

Whatever lands should update this line *and* the comment above it, since
that comment is currently the only record of the design decision.

## 7. Options

**(a) Implement `inverse` (and `solveLinear`) for `DMatZZGMP`.** Mirror the
`DMatZZ` versions at `mat-linalg.hpp:770` and `:792` — `fmpz_mat_inv` /
`fmpz_mat_solve` followed by the `fmpz_is_pm1` denominator check — using
the `FlintZZMat` wrapper that the existing `rank`/`determinant`/`mult`
implementations for `DMatZZGMP` already use for conversion. This is the
right fix: it makes the flag honest, gives `ZZ` a fast correct
unimodular inverse, and finally addresses the 2014 comment. Perhaps a dozen
lines each.

**(b) Don't set the flag; route only `rank` and `det`.** Leave
`hasEngineLinearAlgebra ZZ` false and instead special-case `ZZ` inside
`rank Matrix` and `determinant Matrix` so they call `basicRank`/`basicDet`,
keeping `inverse`'s `quotientRemainder` path intact. Smaller and cannot
regress `inverse`, but leaves `inverse` slow and adds a special case to two
generic methods.

**(c) Replace the boolean flag with per-operation ring hooks — recommended.**
The root problem is that `hasEngineLinearAlgebra` is a single boolean gating
three operations whose implementation status differs per ring. Per-operation
hooks give exactly the granularity the problem needs, and the hooks already
exist: they are the "unreached" `R.determinant` and `R.inverse` from §5.3.
They are unreached because the dispatch was never written, not because the
design was wrong.

This is idiomatic M2, not a workaround. Rings are hash tables full of
per-ring hooks (`R.frac`, `R.dim`, `R.char`, `R.use`, `R.isBasic`,
`R.InverseMethod`), and the interpreter itself dispatches `^-1` through
exactly this mechanism (`d/actors.d:606`).

Sketch:

```m2
-- the initializer means "this ring has the full set"
initializeEngineLinearAlgebra Ring := R -> (
    R.determinant = basicDet;
    R.inverse     = basicInverse;
    R.rank        = basicRank;
    )

-- ZZ opts in partially instead of calling it
ZZ.determinant = basicDet          -- flint fmpz_mat_det
ZZ.rank        = basicRank         -- flint fmpz_mat_rank
-- ZZ.inverse deliberately unset -> falls back to quotientRemainder

-- generic methods consult the hook instead of the boolean
rank Matrix := f -> (
    R := ring f;
    if R.?rank and isBasicMatrix f then R.rank f else rank image f)
```

### The hooks should point at `basicDet`/`basicInverse`/`basicRank`, not carry their own bodies

The existing closures in `initializeEngineLinearAlgebra` are duplicates of
the standalone `basic*` methods, not ring-specific code. Compare
`R.inverse` (`quotring.m2:121-126`) with `basicInverse`
(`quotring.m2:144-150`):

```
R.inverse                              basicInverse
                                       if not isBasicMatrix f then error ...
A := mutableMatrix(f, Dense=>true);    A := mutableMatrix(f, Dense=>true);
R := ring A;                           R := ring A;
if numRows A =!= numColumns A ...      if numRows A =!= numColumns A ...
matrix map(R,rawLinAlgInverse raw A)   matrix map(R,rawLinAlgInverse raw A)
```

Identical apart from the guard. `R.determinant` vs `basicDet` likewise,
differing only in `new R from` (buggy) vs `promote(..., ring f)`.

Nothing in any of these bodies is ring-specific — each is "convert to a
dense mutable matrix, call the raw routine". The captured `R` is either
unused (`R.inverse` shadows it on the very next line) or is exactly the bug
(`new R from`). A per-ring closure therefore buys nothing but a fresh
identical copy of the same body.

So the hook holds a *reference* to the shared implementation, and the
per-ring knowledge is expressed by **which hooks are set**. Consequences:

* `initializeEngineLinearAlgebra` goes from 22 lines to 3, and the
  `new R from` bug and the `R := ring A` shadowing (§5.4) are deleted rather
  than repaired.
* Its four existing call sites (`quotring.m2:97`, `flint.m2:42`,
  `flint.m2:84`, and the `QQ` line) do not change at all.
* `R#"solveLinear"` has nothing to point at — `basicSolve` is one of the
  three names declared at `methods.m2:284` with no definition anywhere. No
  implementation and no caller, so it is deleted, not converted.
* `isBasicMatrix` must stay in the *caller*, because a non-basic matrix has
  to take the fallback rather than error. The duplicate check inside the
  `basic*` methods stays as belt-and-braces for direct callers.

**Keep the existing key names.** The tempting move is to follow M2's
`InverseMethod` convention, but `R.InverseMethod` is already taken for *ring
element* inversion — `ZZ.InverseMethod = x -> 1/x` (`integers.m2:34`,
`flint.m2:127`), plus `QQ` (`rationals.m2:45`) and `CC` (`reals.m2:272`). A
matrix-inverse hook under that name would clobber it. The existing
`R.determinant` / `R.inverse` / `R.rank` names collide with nothing: there is
no `rank Ring` method, and no package sets `.determinant =` or `.rank =` on a
ring.

Why this is better than (a) or (b):

* It fixes the actual defect. Nothing has to pretend ZZ has an `inverse` in
  order to get a fast `det`, and no future ring will hit the same wall.
* **The ZZ speedup lands with no engine work at all**, so the win is not
  blocked on a C++ change. Engine `inverse` for `DMatZZGMP` becomes an
  independent follow-up that just adds `ZZ.inverse = basicInverse`.
* No special case inside `rank Matrix` / `determinant Matrix` — the
  per-ring knowledge lives in the ring's own initialization, which is where
  it belongs. (b) puts it in `matrix1.m2`, where it will rot.
* It gives `rank` a hook, which does not exist today in any form:
  `initializeEngineLinearAlgebra` sets `determinant`, `inverse` and
  `solveLinear` but never `rank`, so `rank` is the one operation with no
  per-ring override at all. Grep confirms no `.rank =` or `?rank` anywhere.

Costs, honestly:

* `hasEngineLinearAlgebra` returns true for every `InexactField`
  unconditionally (§5.4), and `RR`/`CC` never call
  `initializeEngineLinearAlgebra`, so they need hooks set explicitly. The
  good news is there are only two construction sites to touch —
  `new RealField of Number from ZZ` (`reals.m2:76`) and
  `new ComplexField ...` (`reals.m2:85`), both memoized — which covers every
  precision. `RealIntervalField`/`ComplexIntervalField` also match the
  `instance(R, InexactField)` test and must not be dropped on the floor;
  they work today (`det` of an `RRi_53` matrix correctly returns an
  interval) and must still work after.
* `hasEngineLinearAlgebra` is `debug Core`-visible and used by
  `EngineTests` (`LinearAlgebra.Test.Base.m2:510-535`,
  `Test.Driver.m2:23-31`). Keep it as a derived predicate — e.g.
  `R.?determinant or R.?rank or R.?inverse` — rather than removing it.
* Bigger diff than (b), so more review surface. But it is the diff that
  removes the special case permanently instead of adding one.
* The hooks as currently written take no options, so `Strategy` still needs
  handling separately (§5.1) — either in the hook signature or, more simply,
  in `determinant Matrix` before it consults the hook.

Whichever option is chosen, these need doing alongside it:

* A size/density guard in front of `mutableMatrix(f, Dense => true)` in
  `basicRank`/`basicDet`, applied for `QQ` as well as `ZZ` (§4, §5.2).
* Skip the engine branch in `determinant Matrix` when the caller passed an
  explicit `Strategy`, or document that it is ignored (§5.1).
* Delete `basicKernel`, `basicSolve`, `basicRankProfile` (§5.3).
* Update the test and, more importantly, the comment above it (§6).

Interruptibility (§4) is a separate, larger problem — flint has no interrupt
hook — and probably shouldn't block this work, but it is worth a note in the
PR since it is a behaviour change users can notice.

See §8 for the order I'd put these in.

### 7.1 Dispatch mechanism: `lookup` over the ring's parent chain — settled

Landed in `10ebdf3e8d` and `4d2d41ae3f`:

```m2
-- enginering.m2
hasEngineLinearAlgebra Ring := R -> lookup(symbol hasEngineLinearAlgebra, R)
Thing.hasEngineLinearAlgebra = false

-- quotring.m2
initializeEngineLinearAlgebra = R -> (
    R.hasEngineLinearAlgebra = true;
    R.determinant = basicDet)
initializeEngineLinearAlgebra QQ
initializeEngineLinearAlgebra InexactNumber'   -- RR/CC/RRi/CCi, every precision
ZZ.determinant = basicDet                      -- partial: det but not inverse
```

The first draft read the hook with `R.?determinant`, a key on the ring
instance. That works for `ZZ`, `QQ`, `ZZp` and the flint rings, which are
singleton ring objects, but it forces a key onto *every* inexact field —
`RR_53`, `RR_100`, `CC_*`, `RRi_*`, `CCi_*`, one per precision, created lazily
by four memoized constructors at `reals.m2:75-102`. That omission is what
broke `RR`/`CC` (see Status).

`lookup(key, R)` starts at `R` and walks R's **parent** chain, so a key on a
common ancestor is inherited:

```
RR_53, RR_100   : {…, RR_*,   InexactNumber', Number, Thing}
CC_53, CC_100   : {…, CC_*,   InexactNumber', Number, Thing}
RRi_53, CCi_53  : {…, RRi_*,  InexactNumber', Number, Thing}
ZZ, QQ          : {ZZ|QQ, Number, Thing}
ZZ/101, GF 25, QQ[x], ZZFlint, QQFlint, frac S, Weyl, skew
                : {…, RingElement, BasicList, Thing}
```

`InexactNumber'` is the common ancestor of all six inexact fields and of
nothing else, so one install covers every family and every precision, past
and future, with **no change to `reals.m2`**. And because `lookup` starts *at*
`R`, the same call still finds instance keys, so `ZZ`, `QQ`, `ZZp` and the
flint rings work unchanged. Verified across 21 ring types (Weyl algebras,
skew-commutative, `GF`, `frac`, quotients, both flint rings, all four inexact
families): every one returns a proper Boolean, zero `null`s.

Three things worth recording about why it is shaped this way.

**The default goes on `Thing`.** Every parent chain terminates there, so one
assignment is exhaustive by construction. The alternative — defaults on
`Number` and `RingElement`, the two roots actually in play — relies on those
staying the only roots. Getting this wrong is not subtle: a missing default
means `lookup` returns `null`, which then lands in a boolean position and
errors at the call site.

**`Thing.hasEngineLinearAlgebra = false` does not install a method.** After
it, `methods hasEngineLinearAlgebra` still reports only
`(hasEngineLinearAlgebra, Ring)`, and applying the function to a non-Ring
still gives the ordinary "no method found" error. So reusing the method's own
symbol as the data key is safe, and arguably better than a separate name:
`R.hasEngineLinearAlgebra = true` is what a reader would guess, and `lookup`
reads the same slot.

**`initializeEngineLinearAlgebra` had to stop being a method.** It is now a
plain function, which is what lets it accept `InexactNumber'` — a `Type`, not
a `Ring`. This is load-bearing and not obvious from the diff; the tempting
alternative is to make `InexactNumber'` into a ring, and that does not work:

```
InexactNumber' = new InexactField of Number
  reals.m2:50 -> use Ring (enginering.m2:414-415, "generators R;")
              -> generators EngineRing (enginering.m2:422, "R.generators")
              -> error: key not found in hash table: generators
```

Core will not load. `InexactNumber'` is not a real ring and has no
generators, and creating it as an `InexactField` makes it an `EngineRing`,
which drags in the ring construction machinery.

Two lines never to install hooks on: **`Number`**, since `ZZ` and `QQ` are
`{ZZ|QQ, Number, Thing}` and would inherit anything put there, and
**`RingElement`**, likewise for every polynomial and quotient ring.
`InexactNumber'` sits safely below `Number`.

### 7.2 Real hooks (`addHook`/`runHooks`) — considered, set aside

Worth asking, since M2 has a proper hook system and uses it widely
(`syz`, `intersect`, `basis`, `kernel`, `minimalPresentation`, `trim`,
`pushForward`, the `hilbert*` family). Three reasons it is not the right
tool *for this particular job*:

1. **Hooks cannot dispatch on the ring.** `getHookStore` keys on
   `youngest drop(key, 1)` (`methods.m2:609`) — the argument *types* — so all
   `(determinant, Matrix)` hooks live on `Matrix.Hooks`. Every distinction
   here is by ring, so a hook body would still have to ask
   `if lookup(symbol determinant, ring f) =!= null`. Hooks would wrap the
   ring lookup, not replace it. The closest precedents confirm the shape:
   `minimalPresentation` `Strategy => "PID"` (`modules2.m2:191`) and `trim`
   `Strategy => "PID"` (`matrix2.m2:301`) both open by re-testing the ring
   and returning `null` to decline.
2. **`determinant`'s existing `Strategy` collides.** When `Strategy` is
   given, `runHooks` runs only that hook and otherwise errors "unrecognized
   Strategy". Confirmed on a toy hookified method: `Strategy => Engine` and
   `Strategy => Fallback` worked, `Strategy => Cofactor` errored. So
   hookifying `det` means registering `Bareiss`, `Cofactor` and `Dynamic` as
   hooks too, or breaking `det-doc.m2:34-43`. That is a user-visible redesign
   of `det`'s `Strategy`, not a refactor.
3. **Dispatch cost**, on hot methods. Same work, 20000 calls, 2×2 `QQ`
   matrix: bare `R.determinant f` 50 µs/call, ring lookup 59 µs/call,
   `runHooks` 142 µs/call. Hooks roughly triple a small determinant and add
   ~9× the dispatch overhead. Irrelevant at n=100, but `det` and `rank` on
   tiny matrices in loops is common (Polyhedra, toric code, minors). For
   comparison, `lookup(symbol determinant, class QQ)` costs 0.45 µs against
   0.21 µs for `QQ.?determinant` — both negligible.

Where hooks *would* be right: named selection among several engine backends
for one ring (Flint vs FFPACK vs Bareiss vs multimodular), with
`Strategy => "Flint"` meaning something. That is a plausible future for
`det`/`rank`, but it is a different feature. Keep the ring lookup for the
*capability* question and revisit hooks for *algorithm* choice. If hooks are
tried, start with `rank` or `inverse` — neither has a `Strategy` option, so
no collision and no docs to renegotiate.

### 7.3 `inverse`: a two-sided check, not a squareness test

Fixing [#4506](https://github.com/Macaulay2/M2/issues/4506) invites adding
`ensureBasicAndSquare` to `inverse Matrix`. That is too strong. `det` and
`trace` need a representative-independent *scalar*, hence free modules
(§5.6); an inverse is itself a map, and a map's inverse is
representative-independent, so freeness is not required and cover-squareness
is the wrong criterion. Over `S = QQ[x,y]` with `M = coker matrix{{x,y}}` and
`N = coker matrix{{x,y,0},{0,0,1}}` — both ≅ `S/(x,y)`, covers of 1 and 2
generators:

```
f : M -> N     numRows 2, numColumns 1, isBasicMatrix false
f an isomorphism?  true
inverse f  =>  1x2,  g*f == id_M and f*g == id_N
```

Requiring `numRows == numColumns` would reject that.

What works is verifying the candidate is genuinely two-sided, which needs no
squareness test and fixes the free *and* non-free versions of the bug:

```m2
(quo,rem) := quotientRemainder(id_(target m), m);
if rem != 0 or quo * m != id_(source m)
then error "matrix not invertible";
quo
```

Verified: rejects wide 2×3 over `QQ[x,y]` and `ZZ` (#4506), rejects tall,
rejects singular and `det = 2` over `ZZ`; accepts unimodular `ZZ`, units over
`QQ[x,y]`, and the non-free isomorphism above. This also retires the stale
comment at `matrix1.m2:621-622`, which already noted that `rem != 0` was an
inadequate invertibility test.

Two things to preserve while doing it:

* Keep `isBasicMatrix m` in the *branch condition*, not as a precondition —
  it selects the fallback for non-basic matrices. Dropping it routes
  subquotient matrices into the engine path, which then rejects them (see
  Status).
* `basicInverse`'s `numRows =!= numColumns` check is load-bearing today,
  because `inverse Matrix` has no squareness test of its own. If guards move
  out of the `basic*` bodies, that check has to land somewhere.

### 7.4 Sparse matrices: `determinant` needs no guard, `rank` does

§4 recorded that the engine path is much faster on dense matrices and much
slower on sparse ones, and §5.2 proposed a density guard. Measuring properly
changes the conclusion: the two operations behave completely differently, and
the reason has nothing to do with flint.

**flint is density-blind.** At fixed `n`, varying content density over two
orders of magnitude barely moves it — and for `det` the *sparsest* case is the
slowest:

| n | density | `basicRank` | `basicDet` |
| --- | --- | --- | --- |
| 200 | .01 | .0054 | .064 |
| 200 | .255 | .0042 | .0275 |
| 200 | 1.0 | .0068 | .0395 |
| 400 | .005 | .0161 | .7504 |
| 400 | .252 | .0246 | .2512 |
| 400 | 1.0 | .0331 | .3158 |

`fmpz_mat_rank`/`fmpz_mat_det` are dense algorithms; zeros buy nothing.

**The dense conversion costs memory, not time.** `mutableMatrix(f, Dense=>true)`
takes 1.4 ms at n=200 for a near-empty matrix and 4.5 ms for a full one. Its
real cost is space, and that is cleanly linear at **48 bytes per cell**
(measured as delta RSS at n = 1000/2000/3000):

| n | 1000 | 2000 | 3000 | 4000 | 5000 | 10000 |
| --- | --- | --- | --- | --- | --- | --- |
| conversion | 46 MB | 183 MB | 412 MB | 733 MB | 1.1 GB | 4.6 GB |

**There is no sparse engine path.** `rawLinAlgRank` on
`mutableMatrix(A, Dense=>false)` returns `-1`, the error sentinel, because
`mat-linalg.hpp` implements rank/det only for `DMat<ARingZZGMP>`, not `SMat`.
`Dense=>true` is forced. Note also that an immutable `Matrix` is *always*
sparse-stored in the engine — one `vec` per column — so "stored dense" is not
a state a `Matrix` can be in; "stored dense but actually sparse" is precisely
what `basicDet`/`basicRank` construct, and it costs flint the same as a
genuinely dense matrix.

So the entire performance gap lives on the **fallback** side, which runs over
the sparse representation and exploits the actual nonzero pattern.

#### `determinant`: no guard needed

`exteriorPower` is 50–200× slower than `basicDet` at every size and density
measured, *including* the sparsest:

| n | k | `basicDet` | `exteriorPower` |
| --- | --- | --- | --- |
| 200 | 1 | .016 | 1.479 |
| 200 | 4 | .028 | 1.956 |
| 200 | dense | .039 | 4.383 |
| 400 | 1 | .104 | 12.252 |
| 400 | 4 | .135 | 28.942 |
| 400 | dense | — | >40s |
| 800 | any | — | >40s |

There is no regime where the fallback wins, so `ZZ.determinant = basicDet`
unconditionally is right, and the only thing worth guarding is the 48·n²
memory. This is what landed.

#### `rank`: the fallback wins in a narrow corner, and loses catastrophically outside it

`rank image f` runs a Gröbner basis. Random sparse matrices, k nonzeros per
column:

| n | k=1 | k=2 | k≥4 |
| --- | --- | --- | --- |
| 1000 | 0s | .005 | >25s |
| 2000 | 0s | .006 | >25s |
| 4000 | .001 | .016 | >25s |

against `basicRank` at .102/.126 (n=1000), .421/.851 (n=2000),
1.781/5.103 (n=4000).

The cliff is at **4 nonzeros per column, independent of n** — as a fraction
that is 0.4% at n=1000 and 0.1% at n=4000, so "density cutoff" is the wrong
parameterization; it is an absolute per-column count of about 3. Structure
helps the fallback further: a bidiagonal matrix at k=2 stays fast (.001–.05 s
at n=600) even with two-digit entries. Structure only ever helps, so it does
not move the boundary.

The asymmetry that matters: guessing wrong toward the engine costs seconds
and hundreds of megabytes; guessing wrong toward the fallback costs
everything. So any test should be one-sided and biased hard toward the
engine.

Two candidate implementations:

* **Exact count from the engine.** `Ring::n_nonzero_terms`
  (`rings/ring-vecs.cpp:139`) already exists and is used internally by
  `gauss.cpp` and `geovec.hpp`, but is not exposed. Summing it over the
  columns of a `Matrix` gives exact nnz in O(nnz) — no threshold tuning, no
  misclassification. A few lines in `interface/matrix.{h,cpp}` plus the `.dd`
  declaration.
* **Sampling, no engine change.** Sampling `n` entries estimates
  nonzeros-per-column directly, since the expected hit count is `nnz/n`.
  Convenient, but the counts are tiny, so discrimination at the boundary is
  poor: at k=4 the count is Poisson(4), and you would call it sparse (≤3)
  about **43%** of the time — a mistake costing >25 s. Usable only if made
  conservative: ~4n probes with a bail-out threshold around ≤8 nonzeros seen
  catches ~98% of k=1 and ~59% of k=2 while misfiring on k=4 about 2% of the
  time.

If sampling, note that **entry lookup is not O(1)**. `Matrix::elem(i,j)`
(`matrices/matrix.cpp:307`) calls `Ring::get_entry`
(`rings/ring-vecs.cpp:128`), a linear scan of the column's linked list with an
early out on the sorted row index — so a probe costs O(nonzeros in that
column): O(k) sparse, **O(n) dense**. Sampling n entries of a dense matrix is
therefore O(n²), exactly the cost being avoided. Early-exiting as soon as the
nonzero threshold is reached fixes this and is not merely an optimization: on
a dense matrix the first few probes hit immediately, giving O(n) total, and on
a sparse one all n probes are O(k) each, giving O(nnz).

## 8. Suggested implementation order

Everything below assumes option **(c)**. The key consequence of choosing (c)
over (a) is that **the ZZ speedup lands before any engine work**, so the
useful part is not gated on a C++ change and a rebuild cycle.

The ordering principle: land the pieces that stand on their own merits and
are independently reviewable first, so that by the time the ZZ change itself
comes up for review it is two lines and a test update, not a bundle of five
arguable things.

### PR 1 — delete the dead names — **DONE** (`b36864cdda`, `452986136a`)

Pure `.m2`, no behaviour change, no engine rebuild.

* `basicKernel`, `basicSolve`, `basicRankProfile` removed from the
  `setupMethods` list at `methods.m2:284`. No definitions existed anywhere in
  the tree, they were not in `exports.m2`, not documented under
  `Macaulay2Doc/`, and not referenced by `EngineTests`.
* The unreached closure bodies (`R.determinant`, `R.inverse`,
  `R#"solveLinear"`) went too, reducing `initializeEngineLinearAlgebra` to
  the single flag assignment. PR 3 then reintroduces `R.determinant` as a
  live hook pointing at a named function, which is the §7 shape.

### PR 2 — clean up `determinant Matrix` and `trace Matrix` — **DONE**

Pure `.m2`. Two things that touch the same few lines, so they belonged
together; both independent of anything ZZ.

**Stop dropping `Strategy` (§5.1).** Fixed a live bug for `QQ`, `RR`, `CC`
and `ZZp`. `determinant = method(Options => { Strategy => null })`
(`mutablemat.m2:318`), so the default is distinguishable from an explicit
choice and the fix was one added conjunct. Restores what
`Macaulay2Doc/functions/det-doc.m2:34-43` already promises, so no doc change
was needed.

**Drop the duplicated guard (§5.5), keeping the freeness requirement
(§5.6).** `isBasicMatrix f` and `numRows f === numColumns f` were both
unconditionally true where they were tested, so the second condition reduces
to `hasEngineLinearAlgebra ring f`. The two guards were also factored into
one shared checker, with a better message for the non-free case.

As landed:

```m2
ensureBasicAndSquare = f -> (
    if not isBasicMatrix f
    then error "expected a matrix over free modules";
    if numRows f =!= numColumns f
    then error "expected a square matrix")

trace Matrix := RingElement => f -> (
    ensureBasicAndSquare f;
    sum(numRows f, i -> f_(i,i)))

determinant Matrix := RingElement => opts -> f -> (
    ensureBasicAndSquare f;
    if opts.Strategy === null and hasEngineLinearAlgebra ring f
    then basicDet f
    else (exteriorPower(numgens source f, f, opts))_(0,0))
```

Verification:

* Differential test running the original 1997 bodies alongside the new ones
  over 18 cases — engine and non-engine rings, `GF 25`, `ZZ/101`, `RR`,
  `CC`, generic matrices, non-square, three flavours of non-free module,
  `0x0`, `1x1` — 18/18 agree for both `trace` and `det`.
* The newly reachable `Strategy` paths: `Cofactor`, `Bareiss` and `Dynamic`
  over `QQ`, `ZZ` and `QQ[x,y]`, all nine correct.
* In-tree tests: `det.m2`, `testdet.m2`, `det-RR-CC.m2`, `multilin.m2`,
  `rank.m2`, `pfaffians.m2`, `matrix.m2`, `mutmat.m2`, `LU.m2`,
  `division.m2`, `chaincomplexes.m2` — 11 pass, 0 fail.

Doc-side checks, all clean:

* The `Strategy` examples at `ov_matrices.m2:596-600` use `R = ZZ[a..i]`, a
  polynomial ring, so they were already on the `exteriorPower` path and were
  never affected by the bug — it only bit rings carrying the flag.
* The Bareiss caveat at `det-doc.m2:46` ("may differ by a zero divisor") is
  now reachable for engine rings for the first time, but every ring with the
  flag today is a field or `ZZ`, so it does not newly bite.
* `minors` has its own `Strategy` and does not route through
  `determinant Matrix`; unaffected.

Outstanding nit: `ensureBasicAndSquare` is a shared helper with no comment
explaining *why* freeness is required, which is the non-obvious half (§5.6).
The original 1997 guard had no comment either, which is why the reason had to
be reconstructed. Worth a two-line comment so the next reader does not have
to.

Do it before PR 3 so the hook dispatch is written against an
already-correct, already-simplified expression rather than inheriting both
problems. Independent of PR 1.

### PR 3 — the dispatch refactor — **`determinant` DONE** (`10ebdf3e8d`, `4d2d41ae3f`)

Pure `.m2`, no engine rebuild.

Landed: the hook points at the named `basicDet` rather than a per-ring
closure; `determinant Matrix` consults
`(d := lookup(symbol determinant, ring f)) =!= null`;
`hasEngineLinearAlgebra` rebased on `lookup` with the `Thing` default;
`InexactNumber'` carries the hooks for `RR`/`CC`/`RRi`/`CCi`. §7.1 has the
mechanism and the traps.

Still to do:

1. **`rank Matrix`** (`matrix1.m2:674`) on the hook, plus `ZZ.rank`. Unlike
   `determinant` this needs a guard — §7.4 has the numbers and the two
   candidate implementations. This is where most of the remaining §4 speedup
   is: 19.4 s → milliseconds at n=60.
2. **`inverse Matrix`** (`matrix1.m2:626`) on the hook, with the two-sided
   invertibility check from §7.3 rather than `assertBasicAndSquare`. Keep
   `isBasicMatrix m` in the *branch condition*, not as a precondition, or
   subquotient matrices get routed into the engine and rejected.
3. `assertBasicAndSquare` currently lives in `multilin.m2`, but
   `multilin.m2:4` is `needs "matrix1.m2"`. If `inverse` ends up wanting it
   too, move it to `quotring.m2` beside `isBasicMatrix` so the dependency
   runs the right way.

Regression checks for the remaining steps, since they touch every ring with a
hook, not just ZZ:

* `RealIntervalField`/`ComplexIntervalField` inherit through `InexactNumber'`
  and work today — `det` of an `RRi_53` matrix returns `[0,4]`. Keep it so.
* `QQ`, `ZZFlint`, `QQFlint`, `ZZp(101, "Flint")`, `ZZp(101, "Ffpack")` reach
  their hooks by different routes.
* `check EngineTests`.

### PR 4 — give ZZ its hooks — **`determinant` DONE**

```m2
ZZ.determinant = basicDet      -- landed, with a comment saying why it is partial
ZZ.rank        = basicRank     -- outstanding, waits on PR 3 step 1
```

`hasEngineLinearAlgebra ZZ` stays `false`, which is the point of the design:
`inverse` and `rank` keep their old fallbacks, §3 never happens, and the
`EngineTests` assert in §6 passes untouched. Verified: `inverse id_(ZZ^2)`
works and `liftPicToCDiv toricProjectiveSpace 2` succeeds.

Still to do: the comment at
`EngineTests/LinearAlgebra.Test.Base.m2:518`. Its assert still passes, but the
text is now wrong — ZZ *does* have engine `det`. Reword it to be about
`inverse`/`solve` specifically and to say ZZ deliberately has `det` (and
eventually `rank`) but not `inverse`, and why. That comment is the only record
of the 2014 decision.

### PR 5 — the engine work, plus the sparse guard

Now, and only now, does anything need a C++ rebuild. Batch it all here.

1. **`inverse(const DMatZZGMP&, DMatZZGMP&)`** at `mat-linalg.hpp:659`,
   mirroring the `DMatZZ` version at `:770` — `fmpz_mat_inv` followed by
   `fmpz_is_pm1` on the denominator — via the `FlintZZMat` wrapper the
   existing `DMatZZGMP` `rank`/`determinant`/`mult` already use. Then
   `ZZ.inverse = basicInverse`, which is now a one-line opt-in rather than a
   prerequisite for anything.
2. **A nonzero-entry count on `Matrix`**, for the guard below. The engine
   stores one sparse `vec` per column (`gc_vector<vec> mEntries`,
   `matrices/matrix.hpp:22`), so this is O(nnz) and essentially free; from
   `.m2` there is currently no way to get it short of an O(n²) `entries`
   call, which defeats the purpose. New function in
   `interface/matrix.{h,cpp}` plus the `.dd` declaration.
3. **The size/density guard** in front of `mutableMatrix(f, Dense => true)`
   in `basicRank` and `basicDet` (`quotring.m2:139-155`), applied to `QQ` as
   well as `ZZ` — the regression measured in §5.2 is the same code path and
   should not be fixed for one ring only.
4. Optionally `solveLinear` for `DMatZZGMP` at `:675`, mirroring `:792`.
   Unreachable from the top level (§5.3), so this is for honesty and for
   whoever adds ZZ to the `testSolve` ring list, not for users.

**Pick the guard threshold before writing this PR, not during.** The current
dirty tree is already the right state for that measurement: the flag is on,
so both paths are reachable and can be timed against each other across a
grid of sizes and densities.

Note that under (c) the guard is no longer coupled to the ZZ win — PR 4 has
already shipped the speedup — so if the threshold turns out to need real
thought, it can take that thought without holding anything up. That is the
main practical advantage of this ordering over the (a) ordering, where the
guard and the flip were forced into the same PR.

### Later, separately — interruptibility

Not a blocker and not really about ZZ: flint offers no interrupt hook, so
this needs either chunked/abortable wrappers or accepting the behaviour.
Worth one sentence in PR 4's description so it is on the record as a known
behaviour change, and worth its own issue if anyone hits it.

### Summary

| | Touches | Status |
| --- | --- | --- |
| PR 1 dead names | `.m2` | **done** `b36864cdda` `452986136a` |
| PR 2 `det`/`trace` cleanup | `.m2` | **done** `4d2d41ae3f` |
| PR 3 hook dispatch | `.m2` | **done for `determinant`**; `rank`, `inverse` outstanding |
| PR 4 ZZ hooks | `.m2`, tests | **`ZZ.determinant` done**; `ZZ.rank` outstanding |
| PR 5 engine `inverse` + memory guard | `Macaulay2/e`, `.m2` | not started |
| interruptibility | `Macaulay2/e` | not started, not blocking |

Next step is `rank`: `rank Matrix` on the hook plus `ZZ.rank = basicRank`,
with the §7.4 guard. That is the larger half of the §4 win and the only place
a heuristic is actually needed.

---

## 9. Mutable matrices

Everything above concerns the `Matrix` type. `MutableMatrix` has its own
parallel implementations, and they use a **third** dispatch criterion:
`isField ring M` (`mutablemat.m2:311`, `:319`, `:327`).

```m2
rank MutableMatrix := M -> (
    if isField ring M then rawLinAlgRank raw M else rank matrix M)
determinant MutableMatrix := opts -> M -> (
    if numRows M =!= numColumns M then error "expected a square matrix";
    if isField ring M then promote(rawLinAlgDeterminant raw M, ring M)
    else determinant matrix M)
inverse MutableMatrix := M -> (
    if numRows M =!= numColumns M then error "expected square matrix";
    if isField ring M then map(ring M, rawLinAlgInverse raw M)
    else mutableMatrix inverse matrix M)
```

Now that the `Matrix` methods dispatch on `lookup(symbol determinant, ring f)`
(§7.1), `isField` is a second, disagreeing answer to the same question — and
it is wrong in both directions.

**`GF 25` is a field with no hook.** So mutable `det`/`rank` reach the engine,
and they *work*: `det mutableMatrix(B, Dense=>true)` returns `a+2` and `rank`
returns 2. But `hasEngineLinearAlgebra (GF 25)` is `false`, so immutable `det`
over `GF 25` still goes through `exteriorPower`. The engine support exists and
the `Matrix` path does not use it.
`EngineTests/LinearAlgebra.Test.Base.m2:531-533` asserts the absence under the
comment *"The following do NOT have engine linear algebra yet, but they should"*
— so this is a known gap that the hook mechanism makes cheap to close, quite
possibly with no C++ at all. Worth checking the other Galois strategies
(`GF(2^3, Strategy => "Flint" | "FlintBig" | "New" | "Old")`) at the same time,
since `Test.Driver.m2:29-33` lists them all as unasserted.

**`ZZ` has a hook but is not a field.** So mutable `det` over `ZZ` goes
`determinant matrix M` → `determinant Matrix` → `ZZ.determinant` → `basicDet`
→ `mutableMatrix(..., Dense=>true)`. It gets the right answer (`-3` on the
usual 3×3) by round-tripping MutableMatrix → Matrix → MutableMatrix, when
`rawLinAlgDeterminant raw M` was one call away.

Unifying `MutableMatrix` on the same `lookup` fixes both, using the pattern
already landed for `Matrix` rather than new machinery.

### The `-1` sentinel — fixed by #4666

Found while probing this: `rank` of a *sparse* `MutableMatrix` over a field
returned `-1`, silently, as the rank.

```
rank mutableMatrix(matrix{{1_QQ,2},{3,4}}, Dense => false)  =>  -1
```

`rawLinAlgRank` (`interface/mutable-matrix.cpp:824-833`) catches the
"'rank' not implemented for this kind of matrix over this ring" exception,
calls `ERROR(...)`, and returns `-1`; the sentinel reached the user while the
error surfaced only on the *next* operation ("error message bumped").
`det` and `inverse` escaped it because they return pointers, which the `.d`
layer null-checks.

Already fixed in [#4666](https://github.com/Macaulay2/M2/pull/4666), and fixed
at the better layer: `interface.dd` now checks for `-1` and raises
`engineErrorMessage()`, so every caller of `rawLinAlgRank` benefits rather
than just `rank MutableMatrix`.

Two neighbours worth auditing the same way, since they call raw functions with
no guard at all: `nullSpace(MutableMatrix)` (`mutablemat.m2:336`) and
`rowRankProfile`/`columnRankProfile` (`:345`, `:348`). Over `ZZ` both error
rather than returning garbage, which is the right outcome, but it happens by
luck of the return type rather than by design.

### What does *not* carry over

§7.4's sparse heuristic is specific to `Matrix`. A `MutableMatrix` has no
M2-level fallback — there is no `rank image` for a mutable matrix — so there is
no two-algorithm choice to make, and no density question. For mutable matrices
the only question is whether a given (ring, storage) combination is supported
and whether it fails loudly, which is exactly what #4666 settles.

Sequencing note: #4666 already touches
`EngineTests/LinearAlgebra.Test.ZZp.m2` and `tests/normal/mutmat.m2`, the same
tests a dispatch change would need to update. Better to land it first and do
the `isField` unification as a follow-up than to fold them together.

---

## Appendix: reproduction

```m2
-- §1: confirm the flag and what breaks
debug Core
hasEngineLinearAlgebra ZZ                 -- true after the change
det matrix{{1,0},{0,1}}                   -- 1, fast
rank matrix{{1,2},{2,4}}                  -- 1, fast
inverse matrix{{1,0},{0,1}}               -- ERROR: 'invert' not implemented

-- §3: package breakage
needsPackage "AbstractToricVarieties"
liftPicToCDiv toricProjectiveSpace 2      -- ERROR

-- §4: the dense win
setRandomSeed 0
n = 40; A = random(ZZ^n, ZZ^n, Height => 100)
first timing rank A                       -- new
first timing rank image A                 -- old
first timing det A                        -- new
first timing (exteriorPower(n,A))_(0,0)   -- old

-- §4: the sparse loss (run each in a fresh M2 under /usr/bin/time -v)
n = 5000; A = id_(ZZ^n);
first timing rank A                       -- new: 2.56 s, 1.76 GB
first timing rank image A                 -- old: 0.0011 s, 200 MB

-- §4: interruptibility
n = 800; A = random(ZZ^n, ZZ^n, Height => 10^20);
t = currentTime(); alarm 2;
r = try (det A; "finished") else "interrupted";
alarm 0; (r, currentTime() - t)           -- ("interrupted", 11)

-- §5.2: QQ has the same sparse wart today
n = 2000; A = id_(QQ^n);
first timing rank A                       -- 0.68 s
first timing rank image A                 -- 0.0014 s
```
