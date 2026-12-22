#include "basic-rings/aring-padic-flint.hpp"
#include "unit-tests/ARingTest.hpp"

#include <gtest/gtest.h>

template <>
void getElement<M2::ARingPadicFlint>(const M2::ARingPadicFlint& R,
                                     int index,
                                     M2::ARingPadicFlint::ElementType& result)
{
  if (index < 50)
    R.set_from_long(result, index - 25);
  else
    R.random(result);
}

TEST(ARingPadicFlint, Construction)
{
  M2::ARingPadicFlint F(7, 20);

  EXPECT_EQ(M2::ARingPadicFlint::ringID, M2::ring_PadicFlint);
  EXPECT_EQ(F.characteristic(), 0);
  EXPECT_EQ(F.cardinality(), static_cast<size_t>(-1));
  EXPECT_EQ(ringName(F), "(PadicFlint_7)_20");
}

TEST(ARingPadicFlint, RandomizedProperties)
{
  M2::ARingPadicFlint R(7, 20);
  testStorage(R, ntrials);
  testComparisons(R, ntrials);
  // testRingElemRoundTrip(R, ntrials);
  // testFromRingElemConst(R, ntrials);
  testCoercions(R);
  testNegate(R, ntrials);
  testAdd(R, ntrials);
  testSubtract(R, ntrials);
  // testMultiply(R, ntrials);
  // testDivide(R, ntrials);
  // testAxioms(R, ntrials);
  testAliasing(R, ntrials);
  testSubtractMultiple(R, ntrials);
  // testPowerAgreement(R, ntrials / 10);
  // testPowerMpzOutOfRange(R);
  // testSyzygy(R, ntrials);
}
