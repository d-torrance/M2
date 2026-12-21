#include "basic-rings/aring-padic-flint.hpp"

namespace M2 {

ARingPadicFlint::ARingPadicFlint(const fmpz_t p, slong N) : mPrecision(N)
{
  padic_ctx_init(mContext, p, 0, N, PADIC_SERIES);
}

ARingPadicFlint::~ARingPadicFlint() { padic_ctx_clear(mContext); }

void ARingPadicFlint::text_out(buffer& o) const
{
  char* p_str = fmpz_get_str(nullptr, 10, mContext->p);
  o << "(PadicFlint_" << p_str << ")_" << mPrecision;
  flint_free(p_str);
}

}  // namespace M2
