#ifndef M2_BASIC_RINGS_ARING_PADIC_FLINT_HPP_
#define M2_BASIC_RINGS_ARING_PADIC_FLINT_HPP_

#include "basic-rings/aring.hpp"
#include "exceptions.hpp"

#include <flint/padic.h>

namespace M2 {

class ARingPadicFlint : public SimpleARing<ARingPadicFlint>
{
 public:
  static const RingID ringID = ring_PadicFlint;

  typedef padic_struct ElementType;
  typedef ElementType elem;

  ARingPadicFlint(const fmpz_t p, const slong N);
  ARingPadicFlint(const ulong p, const slong N);
  ~ARingPadicFlint();

  size_t characteristic() const { return 0; }
  size_t cardinality() const { return static_cast<size_t>(-1); }
  unsigned int computeHashValue(const ElementType& a) const
  {
    ulong u = fmpz_get_ui(padic_unit(&a));
    ulong v = padic_val(&a);
    ulong N = padic_prec(&a);

    return static_cast<unsigned int>(5021 * u + 6803 * v + 8849 * N);
  }
  void text_out(buffer& o) const;
  void elem_text_out(buffer& o,
                     const ElementType& a,
                     bool p_one = true,
                     bool p_plus = false,
                     bool p_parens = false) const;

  bool is_unit(const ElementType& f) const { return not is_zero(f); }
  bool is_zero(const ElementType& f) const { return padic_is_zero(&f); }
  bool is_equal(const ElementType& f, const ElementType& g) const
  {
    return padic_equal(&f, &g);
  }
  int compare_elems(const ElementType& f, const ElementType& g) const
  {
    // compare valuation; break ties w/ unit part (consistent w/ Sage)

    // treat zero separately (infinite valuation but stored as 0)
    if (is_zero(f))
      {
        if (is_zero(g))
          return 0;
        else
          return 1;
      }
    if (is_zero(g)) return -1;

    slong f_val = padic_val(&f);
    slong g_val = padic_val(&g);

    if (f_val > g_val) return 1;
    if (f_val < g_val) return -1;

    int cmp = fmpz_cmp(padic_unit(&f), padic_unit(&g));
    if (cmp > 0) return 1;
    if (cmp < 0) return -1;
    return 0;
  }

  void init(ElementType& result) const { padic_init2(&result, mPrecision); }
  void init_set(ElementType& result, const ElementType& a) const
  {
    init(result);
    set(result, a);
  }
  void set(ElementType& result, const ElementType& a) const
  {
    padic_set(&result, &a, mContext);
  }
  void set_zero(ElementType& result) const { padic_zero(&result); }

  static void clear(ElementType& result) { padic_clear(&result); }

  void set_from_long(ElementType& result, long a) const
  {
    padic_set_si(&result, a, mContext);
  }

  void set_var(ElementType& result, int v) const
  {
    (void)v;
    padic_one(&result);
  }

  void set_from_mpz(ElementType& result, mpz_srcptr a) const
  {
    padic_set_mpz(&result, a, mContext);
  }
  bool set_from_mpq(ElementType& result, mpq_srcptr a) const
  {
    padic_set_mpq(&result, a, mContext);
    return true;
  }

  void negate(ElementType& result, const ElementType& a) const
  {
    padic_neg(&result, &a, mContext);
  }

  bool invert(ElementType& result, const ElementType& a) const
  {
    if (is_unit(a))
      {
        padic_inv(&result, &a, mContext);
        return true;
      }
    set_zero(result);
    return false;
  }

  void add(ElementType& result,
           const ElementType& a,
           const ElementType& b) const
  {
    padic_add(&result, &a, &b, mContext);
  }

  void subtract(ElementType& result,
                const ElementType& a,
                const ElementType& b) const
  {
    padic_sub(&result, &a, &b, mContext);
  }

  void subtract_multiple(ElementType& result,
                         const ElementType& a,
                         const ElementType& b) const
  {
    ElementType ab;
    init(ab);
    mult(ab, a, b);
    subtract(result, result, ab);
    clear(ab);
  }

  void mult(ElementType& result,
            const ElementType& a,
            const ElementType& b) const
  {
    padic_mul(&result, &a, &b, mContext);
  }

  void divide(ElementType& result,
              const ElementType& a,
              const ElementType& b) const
  {
    if (is_zero(b)) throw exc::division_by_zero_error();
    padic_div(&result, &a, &b, mContext);
  }

  void power(ElementType& result, const ElementType& a, long n) const
  {
    if (n < 0 && is_zero(a)) throw exc::division_by_zero_error();
    padic_pow_si(&result, &a, n, mContext);
  }

  void power_mpz(ElementType& result, const ElementType& a, mpz_srcptr n) const
  {
    if (mpz_fits_slong_p(n))
      power(result, a, mpz_get_si(n));
    else
      throw exc::engine_error("exponent too large");
  }

  void swap(ElementType& a, ElementType& b) const { padic_swap(&a, &b); }

  void random(ElementType& result) const
  {
    padic_randtest(&result, mRandomState, mContext);
  }

 private:
  padic_ctx_t mContext;
  slong mPrecision;
  mutable flint_rand_t mRandomState;
};

}  // namespace M2

#endif  // M2_BASIC_RINGS_ARING_PADIC_FLINT_HPP_
