// Copyright 2008 by Michael Stillman

#ifndef _rand_h_
#  define _rand_h_

#  include "engine-includes.hpp"

/**
   Randomization interface routines
 */

#  if defined(__cplusplus)
extern "C" {
#  endif

void rawRandomInitialize();

void rawSetRandomSeed(mpz_srcptr newseed);

void rawSetRandomMax(mpz_srcptr);

unsigned long rawRandomULong(unsigned long max);
/* generate a random number in the range 0..max-1 */

int32_t rawRandomInt(int32_t max);
/* generate a random number in the range 0..max-1 */

mpz_srcptr rawRandomInteger(mpz_srcptr maxN);
/* if height is the null pointer, use the default height */

void rawSetFareyApproximation(mpq_ptr result, mpfr_srcptr x, mpz_srcptr height);
/* sets result = the nearest rational to x w/ denominator <= height */

mpq_srcptr rawFareyApproximation(mpfr_srcptr x, mpz_srcptr height);
/* returns the nearest rational to x w/ denominator <= height */

mpq_srcptr rawRandomQQ(mpz_srcptr height);
/* returns random a/b, where 1 <= b <= height, 1 <= a <= height */
/* if height is the null pointer, use the default height */

void rawSetRandomQQ(mpq_ptr result, mpz_srcptr height);
/* sets result = random a/b, where 1 <= b <= height, 1 <= a <= height */
/* if height is the null pointer, use the default height */

mpfr_srcptr rawRandomRRUniform(unsigned long prec);
/* returns a uniformly distributed random real with the given precision, in
 * range [0.0,1.0] */

mpfr_srcptr rawRandomRRNormal(unsigned long prec);
/* returns a normally distributed random real with the given precision */

gmp_CC rawRandomCC(unsigned long prec);

void randomMpfr(mpfr_t result);

double randomDouble();

int system_randomint();

#  if defined(__cplusplus)
}
#  endif

#endif

// Local Variables:
// indent-tabs-mode: nil
// End:
