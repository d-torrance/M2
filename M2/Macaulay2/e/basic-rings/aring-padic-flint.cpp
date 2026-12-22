#include "basic-rings/aring-padic-flint.hpp"

namespace M2 {

ARingPadicFlint::ARingPadicFlint(const fmpz_t p, const slong N) : mPrecision(N)
{
  FLINT_RAND_INIT(mRandomState);
  padic_ctx_init(mContext, p, 0, N, PADIC_SERIES);
}

ARingPadicFlint::ARingPadicFlint(const ulong p, const slong N) : mPrecision(N)
{
  fmpz_t bigp;
  FLINT_RAND_INIT(mRandomState);
  fmpz_init_set_ui(bigp, p);
  padic_ctx_init(mContext, bigp, 0, N, PADIC_SERIES);
}

ARingPadicFlint::~ARingPadicFlint()
{
  FLINT_RAND_CLEAR(mRandomState);
  padic_ctx_clear(mContext);
}

void ARingPadicFlint::text_out(buffer& o) const
{
  char* p_str = fmpz_get_str(nullptr, 10, mContext->p);
  o << "(PadicFlint_" << p_str << ")_" << mPrecision;
  flint_free(p_str);
}

void ARingPadicFlint::elem_text_out(buffer& o,
                                    const ElementType& a,
                                    bool p_one,
                                    bool p_plus,
                                    bool p_parens) const
{
  if (p_plus) o << "+";
  if (!p_one && padic_is_one(&a)) return;

  // don't show parentheses for 1-digit p-adics (0..p-1)
  p_parens = p_parens &&
             (padic_val(&a) != 0 || fmpz_cmp(padic_unit(&a), mContext->p) >= 0);

  if (p_parens) o << "(";
  char* str = padic_get_str(nullptr, &a, mContext);
  o << str;
  flint_free(str);
  if (p_parens) o << ")";
}

}  // namespace M2
