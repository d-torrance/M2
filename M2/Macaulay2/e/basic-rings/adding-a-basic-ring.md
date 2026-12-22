# Adding a basic ring to the engine

This page describes how to add a new *basic ring* (a coefficient ring such as
`QQ`, `ZZ/p`, `GF(q)`, or `RR_53`) to the Macaulay2 engine, from the C++
class up to the top-level constructor. Code examples use a placeholder ring
`ARingFoo`; references to existing rings point to working code to copy from.

It covers only the engine ring. If your ring needs a new external library or a
new native interpreter type, see
[Adding a Library for Interval Arithmetic](https://github.com/Macaulay2/M2/wiki/Internals:-Adding-a-Library-for-Interval-Arithmetic),
which walks through all three for `RRi`.

Other useful background:

- [Class Hierarchy in the Engine](https://github.com/Macaulay2/M2/wiki/Internals:-Class-Hierarchy-in-the-Engine)
- [promote and lift](https://github.com/Macaulay2/M2/wiki/Internals:-promote-and-lift)
- [Engine Unit Tests](https://github.com/Macaulay2/M2/wiki/Internals:-Engine-Unit-Tests)
- `M2/Macaulay2/e/README.md`, which describes how the engine, the
  interpreter, and the top level fit together

## The ARing class

A basic ring is a C++ class in `M2/Macaulay2/e/basic-rings`, called an
*ARing*. The template `ConcreteRing<T>` in `basic-rings/aring-glue.hpp`
wraps it as an engine `Ring`, so the rest of the engine never sees the ARing
directly.

### Files and build lists

Each ARing is a header and a source file with the same stem, for example
`basic-rings/aring-foo.hpp` and `basic-rings/aring-foo.cpp`. Name it after
the representation as well as the ring when there could be more than one
(`aring-QQ-flint`, `aring-QQ-gmp`).

Add the stem, without a suffix, to both build systems:

- `M2/Macaulay2/e/Makefile.files.in`, in the `INTERFACE` list
- `M2/Macaulay2/e/CMakeLists.txt`, in the `SRCLIST` list

Both build systems append `.cpp` and `.hpp` to every name in these lists, so
both files must exist, even if the `.cpp` is empty for now.
`Makefile.files.in` is a configure input, so rerun `config.status` (or
configure) after editing it.

### The class skeleton

An ARing derives from `SimpleARing`, passing itself as the template argument:

```cpp
#include "basic-rings/aring.hpp"

namespace M2 {

class ARingFoo : public SimpleARing<ARingFoo>
{
};

}
```

`SimpleARing` supplies an `Element` class, a wrapper that initializes an
element with the ring's `init` and clears it with the ring's static `clear`
when it goes out of scope, and a few helpers built on the ring's own members.

The full set of members an ARing must provide is listed in `DummyRing` in
`basic-rings/aring.hpp`. Nothing checks for them when the class is compiled
on its own; missing members only show up as errors once something
instantiates `ConcreteRing<ARingFoo>`.

The class has a `public` section followed by a `private` one. The public
section holds the ring ID and element type (see [Members](#members)) and the
member functions (see [Methods](#methods)); the private section holds the data
that defines the ring. Within the public section, existing rings such as
`ARingGFFlintBig` and `ARingRRR` list the member functions in roughly the
order this page describes them: ring information, predicates and comparison,
initializing and setting elements, arithmetic, printing, and random elements.
Following that order makes it easy to compare a new ring with the old ones.

## Members

This section covers what an ARing declares and stores: the public ring ID and
element type, and the private data that defines the ring. Member functions are
under [Methods](#methods).

### Public members

#### Ring ID

Each ARing has an entry in `enum RingID` in `basic-rings/aring.hpp`. Add one
for the new ring just before `ring_old`, the catch-all ID for rings that
aren't `ConcreteRing`s:

```cpp
enum RingID {
  ...
  ring_tower_ZZp,
  ring_Foo,
  ring_old      ///< refers to all rings which are not ConcreteRing's.
};
```

The ARing exposes its ID as a public static constant:

```cpp
class ARingFoo : public SimpleARing<ARingFoo>
{
 public:
  static const RingID ringID = ring_Foo;
  ...
};
```

`ConcreteRing<ARingFoo>` returns this constant from its virtual `ringID()`
member, which is how the rest of the engine tells which concrete ring is
behind a `Ring*`. For example, the promote and lift code in `aring-glue.hpp`
switches on it. Code only compares IDs by name, so inserting an entry
doesn't break anything.

#### Element type

The ARing names the type of its elements with two public typedefs:

```cpp
class ARingFoo : public SimpleARing<ARingFoo>
{
 public:
  ...
  typedef foo_struct ElementType;
  typedef ElementType elem;
  ...
};
```

`ElementType` is what the ARing's own member functions work with. It is
separate from `ring_elem`, the generic type the rest of the engine uses;
converting between the two comes later. `elem` is an alias that the
mutable-matrix code still uses (`SMat` in `basic-mutable-matrices/smat.hpp`
and `mutable-matrices/mutablemat-defs.hpp`), so define both.

If the element is a GMP or FLINT type, use the underlying struct (`fmpz`,
`fmpq`, `fq_nmod_struct`, `__mpq_struct`), not the library's `_t` typedef.
Types like `fmpq_t` are one-element arrays, which make passing by reference
automatic in C. As a C++ `ElementType`, an array can't be returned by value,
assigned, or stored in a `std::vector`. Some ARings return elements by
value, for example `from_ring_elem_const` in `ARingQQFlint`. With the
struct, you pass `&a` to the library functions instead.

### Private members

The data that defines the ring goes in private data members at the bottom of
the class:

```cpp
class ARingFoo : public SimpleARing<ARingFoo>
{
 private:
  foo_param_t mParameter;
};
```

What that data is depends on the ring: a precision (`unsigned long
mPrecision` in `ARingRRR`), a modulus (`nmod_t mModulus` in `ARingZZpFlint`),
a library context (`fq_nmod_ctx_t mContext` in `ARingGFFlintBig`), or another
ARing (`const ARingRR mRR` in `ARingCC`). Rings with no parameters, such as
`ARingQQFlint`, have none. Mark a member
`mutable` only if it changes inside `const` member functions, as the
`flint_rand_t` random states in the FLINT rings do (see
[Random elements](#random-elements)).

## Methods

### Constructor and destructor

The constructor takes the ring's parameters and initializes the members.
Plain values go in the initializer list; library objects that need an
initialization call are set up in the body, and the destructor clears them:

```cpp
class ARingFoo : public SimpleARing<ARingFoo>
{
 public:
  ARingFoo(foo_param_t param);
  ~ARingFoo();
  ...
};
```

```cpp
ARingFoo::ARingFoo(foo_param_t param) : mParameter(param)
{
  // initialize any library objects
}

ARingFoo::~ARingFoo()
{
  // clear the library objects initialized in the constructor
}
```

A constructor that only has an initializer list is defined in the class body,
as in `ARingRRR`. One with a real body is declared in the header and defined
in the `.cpp`, as in `ARingZZpFlint` and `ARingGFFlintBig`; the destructor
goes with it.

The destructor does run. `ConcreteRing<ARingFoo>` owns the ARing through a
`std::unique_ptr`, and every engine `Ring` derives from `our_gc_cleanup` (in
`newdelete.hpp`), which registers a garbage-collector finalizer that calls
the virtual destructor. So when a ring becomes unreachable and is collected,
`~ARingFoo` is called and must release everything the constructor acquired.

If the parameter is a library type, such as an `fmpz_t`, a second constructor
taking a machine integer saves the unit tests from building one by hand
(see [Unit tests](#unit-tests)).

### Ring information

A few members describe the ring itself rather than its elements:

```cpp
class ARingFoo : public SimpleARing<ARingFoo>
{
 public:
  ...
  size_t characteristic() const { return 0; }
  size_t cardinality() const { return static_cast<size_t>(-1); }
  unsigned int computeHashValue(const ElementType& a) const { /* ... */ }
  void text_out(buffer& o) const;
  ...
};
```

`characteristic` returns the ring's characteristic. `cardinality` returns
the number of elements, with the largest `size_t`, written
`static_cast<size_t>(-1)`, standing for "infinite". No engine code calls
`cardinality`; only the unit tests do, so it is optional.

`computeHashValue` hashes an element; the engine calls it whenever a ring
element is hashed, for example by `RingElement::computeHashValue`. Equal
elements must get equal hashes, so base it on the same data `is_equal`
compares. A common form is a linear combination of the element's parts with
arbitrary constant multipliers, as in `ARingQQFlint`. Do the arithmetic in an
unsigned type such as `unsigned long`: signed overflow is undefined behavior
in C++, while unsigned arithmetic wraps around.

`text_out` writes the ring's name, which appears in the engine's debugging
output. `ARingQQFlint` writes a fixed string; `ARingRRR` includes its
precision.

### Predicates and comparison

```cpp
class ARingFoo : public SimpleARing<ARingFoo>
{
 public:
  ...
  bool is_unit(const ElementType& f) const { /* ... */ }
  bool is_zero(const ElementType& f) const { /* ... */ }
  bool is_equal(const ElementType& f, const ElementType& g) const { /* ... */ }
  int compare_elems(const ElementType& f, const ElementType& g) const
  {
    /* -1, 0, or 1 */
  }
  ...
};
```

`is_zero` and `is_equal` usually call the library's own predicates. For a
field, `is_unit` is just `not is_zero(f)`, as in `ARingQQFlint`.

`compare_elems` defines the order the engine sorts elements by: the top
level's `?` on ring elements calls it (through `rawRingElementCompare`), and
so do comparisons of polynomials and vectors whose terms otherwise agree. It
has to be a total order that returns 0 exactly when `is_equal` is true, but it
needs no mathematical meaning; rings without a natural order, such as `GF(q)`,
still define one. It must return exactly -1, 0, or 1. The top level treats
-2 as an engine error and maps the result to `<`, `==`, or `>` by table
lookup, so any other value fails. Library comparison functions often promise
only a negative, zero, or positive result, so normalize theirs, as
`ARingQQFlint` does with `fmpq_cmp`.

### Initializing, setting, and clearing elements

These members create elements, give them values, and destroy them. `init`
and `init_set` start an element's life, as an empty element or as a copy of
another; `clear` ends it. `SimpleARing`'s `Element` wrapper calls `init` or
`init_set` when it creates an element and `clear` when it destroys one. The
`set*` members give an existing element a new value, and `swap` exchanges
the values of two. All of them run for every temporary and every matrix
entry, so define them in the class body, where they are inline:

```cpp
class ARingFoo : public SimpleARing<ARingFoo>
{
 public:
  ...
  void init(ElementType& result) const { /* initialize result */ }
  void init_set(ElementType& result, const ElementType& a) const
  {
    init(result);
    set(result, a);
  }
  void set(ElementType& result, const ElementType& a) const
  {
    /* copy a into result */
  }
  void set_zero(ElementType& result) const { /* set result to 0 */ }
  void swap(ElementType& a, ElementType& b) const { /* ... */ }
  static void clear(ElementType& result) { /* free result's memory */ }
  void set_from_long(ElementType& result, long a) const { /* ... */ }
  void set_var(ElementType& result, int v) const { /* ... */ }
  void set_from_mpz(ElementType& result, mpz_srcptr a) const { /* ... */ }
  bool set_from_mpq(ElementType& result, mpq_srcptr a) const
  {
    /* set result to a, or return false if a has no image in the ring */
  }
  ...
};
```

These are the members the engine's templates call directly, so a ring that
leaves one out fails to compile once `ConcreteRing<ARingFoo>` is instantiated:

| member | called by |
|---|---|
| `init`, `init_set`, `clear` | the `Element` wrapper |
| `set` | `ConcreteRing` and the mutable-matrix code |
| `set_zero` | the mutable-matrix code |
| `swap` | the mutable-matrix code |
| `set_from_long` | `ConcreteRing::from_long`, the mutable-matrix code |
| `set_from_mpz` | `ConcreteRing::from_int` |
| `set_from_mpq` | `ConcreteRing::from_rational` |
| `set_var` | `ConcreteRing::var` |

`set_from_mpq` returns `bool` so that a ring can refuse a rational with no
image, as `ARingZZpFlint` does when the characteristic divides the
denominator. `set_var(result, v)` sets `result` to the `v`th generator of
the ring. Only rings with a generator, such as `GF(q)`, give it a meaning;
the others, such as `ARingQQFlint` and `ARingRRR`, ignore `v` and set
`result` to 1.

`DummyRing` also lists conversions from real and complex numbers
(`set_from_BigReal` and so on), but `ConcreteRing` doesn't call those
directly. It calls free functions such as `get_from_BigReal` in
`aring-translate.hpp`, whose generic versions return `false` ("no
conversion"). A ring that accepts real numbers adds an overload of the free
function for itself, as `ARingRRR` does; a ring that doesn't needs nothing.

All of these except `clear` are `const` member functions: they may change
`result` but not the ring. The engine reaches ARings through `const`
references (the `Element` wrapper's constructors, for example, take a
`const ARingFoo&`), and only `const` member functions can be called through
those. If the element type carries ring data, `init` sets it from the ring's
members; `ARingRRR` uses `mpfr_init2(&result, mPrecision)`, so every element
gets the ring's precision rather than the library's default.

`init_set` is usually just `init` followed by `set`, as above and in
`ARingGFFlintBig`. Writing it that way keeps the initialization and the
copying each in one place, and costs nothing, since all three are inline.

`swap` exchanges two elements without copying them, usually with the
library's own swap (`fmpq_swap`, `mpfr_swap`).

`clear` is `static`: it belongs to the class, not to a ring object, and so
can't use the ring's members. It has to be, because `Element` stores only the
value, not the ring, and its destructor calls `ARingFoo::clear(...)` directly.
For types that need no cleanup, such as `double` in `ARingRR`, `clear` does
nothing. If the library's clear function needs the ring's context, as
`fq_nmod_clear` does, `SimpleARing`'s wrapper won't work; `ARingGFFlintBig`
defines its own `Element` that keeps a pointer to the context.

### Arithmetic

```cpp
class ARingFoo : public SimpleARing<ARingFoo>
{
 public:
  ...
  void negate(ElementType& result, const ElementType& a) const { /* ... */ }
  void invert(ElementType& result, const ElementType& a) const { /* ... */ }
  void add(ElementType& result,
           const ElementType& a,
           const ElementType& b) const { /* ... */ }
  void subtract(ElementType& result,
                const ElementType& a,
                const ElementType& b) const { /* ... */ }
  void subtract_multiple(ElementType& result,
                         const ElementType& a,
                         const ElementType& b) const { /* result -= a*b */ }
  void mult(ElementType& result,
            const ElementType& a,
            const ElementType& b) const { /* ... */ }
  void divide(ElementType& result,
              const ElementType& a,
              const ElementType& b) const { /* ... */ }
  void power(ElementType& result, const ElementType& a, long n) const;
  void power_mpz(ElementType& result,
                 const ElementType& a,
                 mpz_srcptr n) const { /* ... */ }
  ...
};
```

Like the `set*` members, each writes its answer into `result`, which the
caller has already initialized, and leaves the ring alone. Most are one call
to the library. `ConcreteRing` calls `negate`, `invert`, `add`, `subtract`,
`mult`, `divide`, `power`, and `power_mpz` to implement the matching engine
operations; the dense and sparse vector code in
`basic-rings/vector-arithmetic.hpp` calls `subtract_multiple`.

`result` may be the same object as `a` or `b`: the engine computes `a = a + b`
as `add(a, a, b)`. GMP, MPFR, and FLINT functions allow this. If a library
function doesn't, compute into a temporary and `set` or `swap` it into
`result`.

`subtract_multiple(result, a, b)` sets `result` to `result - a*b`. It
accumulates into `result` rather than overwriting it. Use the library's
fused function if it has one (`fmpq_submul` in `ARingQQFlint`); otherwise
multiply into a temporary and subtract, as `ARingCCC` does with an `Element`.

`divide` throws `exc::division_by_zero_error` (from `exceptions.hpp`) when
`b` is zero, as `ARingQQFlint` and `ARingGFFlintBig` do, rather than leaving
it to the library, which may abort. `invert` handles a non-unit the same way
in `ARingGFFlintBig`. `ARingQQFlint` instead returns `bool`, `false` for a
non-unit, and sets `result` to zero. `ConcreteRing` ignores the return value
either way.

`power` raises `a` to a machine-integer power. Through `invert`, a negative
power of zero throws `exc::division_by_zero_error` in `ARingGFFlintBig`. The
type of `n` varies from ring to ring (`int` in `ARingGFFlintBig`, `long` in
`ARingQQFlint`); `ConcreteRing` passes an `int`, so either works.
`power_mpz` takes an arbitrary-size exponent. Rings without a library
function for that convert `n` to a machine integer, call `power`, and throw
`exc::engine_error("exponent too large")` if it doesn't fit, as
`ARingQQFlint` does.

### Printing elements

```cpp
class ARingFoo : public SimpleARing<ARingFoo>
{
 public:
  ...
  void elem_text_out(buffer& o,
                     const ElementType& a,
                     bool p_one = true,
                     bool p_plus = false,
                     bool p_parens = false) const;
  ...
};
```

`elem_text_out` writes an element to `o`. It is how the engine prints a
coefficient inside a polynomial, so the three flags describe where the
coefficient sits:

- `p_one`: if false, the element is a coefficient in front of a monomial, so
  print nothing for 1 (and only `-` for -1).
- `p_plus`: if true, the element follows another term, so print a `+` before
  it unless it starts with `-`.
- `p_parens`: if true, the element is multiplied by a monomial, so put
  parentheses around anything that would otherwise read wrong, such as a sum.

`ARingQQFlint::elem_text_out` is a short example of the first two. A ring
whose elements always print as a single number or a fraction can ignore
`p_parens`, as `ARingQQFlint` does. Library functions that return a string,
such as FLINT's `*_get_str`, allocate it; free it with the library's own
function (`flint_free`) once it has been written to `o`.

### Random elements

```cpp
class ARingFoo : public SimpleARing<ARingFoo>
{
 public:
  ...
  void random(ElementType& result) const { /* ... */ }
  ...
};
```

`ConcreteRing::random` calls `random`. The engine uses it to fill random
matrices (`rawRandomConstantMatrix`, behind the top level's
`random(Module, Module)`) and random mutable matrices. The top level's
`random R` for the ring itself is a separate top-level method. `ARingRRR`
and `ARingZZpFlint` draw from the engine's own generator in
`interface/random.h` (`randomMpfr`, `rawRandomULong`), which `setRandomSeed`
reseeds. The FLINT rings `ARingQQFlint` and `ARingGFFlintBig`
use FLINT's generators (`fmpq_randtest`, `fq_nmod_randtest`) with a
`flint_rand_t` member, which `setRandomSeed` does not reseed. That member
changes on every draw, so it is `mutable`; the constructor initializes it
with `FLINT_RAND_INIT` and the destructor clears it with `FLINT_RAND_CLEAR`.

### Header or source file

Define small members that run per element or per operation in the class
body, where they are inline: `init`, `set`, the arithmetic,
`computeHashValue`, and so on. Put members that run rarely or have longer
bodies in the `.cpp`: the constructor and destructor, `text_out`,
`elem_text_out`, and later `eval`. Whether a function allocates memory doesn't
decide it; `init` usually allocates and still belongs in the header. A body
that needs extra headers is another reason to use the `.cpp`, since the
includes then stay out of every file that includes the ARing's header.

## Unit tests

The engine's unit tests, in `M2/Macaulay2/e/unit-tests`, use GoogleTest and
call the ARing's members directly, without `ConcreteRing` or the
interpreter. They can be started as soon as the ring constructs and grow
along with it. `unit-tests/STYLE.md` has the directory's conventions; this
section covers what is specific to a new ARing.

### The test file

Put the tests in `unit-tests/ARingFooTest.cpp` and register it in both build
systems:

- `M2/Macaulay2/e/unit-tests/Makefile.files`, as `ARingFooTest` in the
  `UNITTEST_CCFILES` list
- `M2/Macaulay2/e/CMakeLists.txt`, as `unit-tests/ARingFooTest.cpp` in the
  sources of `M2-unit-tests`

A file missing from a list is silently left out of that build.

The file includes the ARing's header and `unit-tests/ARingTest.hpp`, which
has the shared tests:

```cpp
#include "basic-rings/aring-foo.hpp"
#include "unit-tests/ARingTest.hpp"

#include <gtest/gtest.h>
```

### Ring-specific tests

Check what only this ring knows, such as its ID, characteristic, and name:

```cpp
TEST(ARingFoo, Construction)
{
  M2::ARingFoo R(/* parameters */);

  EXPECT_EQ(M2::ARingFoo::ringID, M2::ring_Foo);
  EXPECT_EQ(R.characteristic(), 0);
  EXPECT_EQ(ringName(R), "...");
}
```

`ringName`, from `ARingTest.hpp`, returns what `text_out` writes.

### Shared tests

`ARingTest.hpp` has function templates that check the contracts every ARing
must meet, for example `testStorage` (`set`, `init_set`, `set_zero`, and
`swap`), `testComparisons` (`is_equal`, `compare_elems`, and
`computeHashValue` agree), `testAliasing` (arithmetic with `result` equal to
an input), `testSubtractMultiple`, `testAdd`, and `testCoercions`. They draw
their inputs from a `getElement` specialization, which each test file
defines for its ring. It sets `result` to the `index`th test element; a
common form is a run of small integers followed by random elements:

```cpp
template <>
void getElement<M2::ARingFoo>(const M2::ARingFoo& R,
                              int index,
                              M2::ARingFoo::ElementType& result)
{
  if (index < 50)
    R.set_from_long(result, index - 25);
  else
    R.random(result);
}
```

Then call the shared tests that apply from one test:

```cpp
TEST(ARingFoo, RandomizedProperties)
{
  M2::ARingFoo R(/* parameters */);
  testStorage(R, ntrials);
  testComparisons(R, ntrials);
  testCoercions(R);
  testNegate(R, ntrials);
  testAdd(R, ntrials);
  ...
}
```

A shared test only compiles once the ring has every member it calls, so add
each one as its members are written. Some check laws that hold exactly only
in some rings, for example `testAxioms` in a ring with rounding. Leave those
out and say why next to the call; `STYLE.md` describes how to record
exclusions and known defects. `testFiniteField` bundles the tests that apply
to a finite field, as `ARingZZpTest.cpp` and `ARingGFTest.cpp` use it.

The shared tests label each trial with its inputs, printed by
`elem_text_out`, so it needs to exist before they link.

### Running the tests

With autotools, run `make check` in `Macaulay2/e/unit-tests` in the build
tree. It builds the `M2-unit-tests` binary there and runs every test:

```sh
make -C Macaulay2/e/unit-tests check
```

The `GTEST_FILTER` make variable, `*` by default, is passed to the binary as
`--gtest_filter`, so it runs just the tests whose names match:

```sh
make -C Macaulay2/e/unit-tests check GTEST_FILTER='ARingFoo*'
```

With CMake, build the `M2-unit-tests` target and run the tests through
`ctest`, whose test names start with `unit-tests:`:

```sh
cmake --build . --target M2-unit-tests
ctest -R 'unit-tests:ARingFoo' --output-on-failure
```

Either way, the binary also runs on its own. It is
`Macaulay2/e/unit-tests/M2-unit-tests` in an autotools build and
`Macaulay2/e/M2-unit-tests` in a CMake one:

```sh
./M2-unit-tests --gtest_filter='ARingFoo*'
```
