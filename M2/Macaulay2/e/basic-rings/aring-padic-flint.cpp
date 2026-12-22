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

}  // namespace M2
