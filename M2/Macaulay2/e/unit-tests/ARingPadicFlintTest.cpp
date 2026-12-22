#include "basic-rings/aring-padic-flint.hpp"
#include "unit-tests/ARingTest.hpp"

#include <gtest/gtest.h>

TEST(ARingPadicFlint, Construction)
{
  M2::ARingPadicFlint F(7, 20);

  EXPECT_EQ(M2::ARingPadicFlint::ringID, M2::ring_PadicFlint);
  EXPECT_EQ(F.characteristic(), 0);
  EXPECT_EQ(F.cardinality(), static_cast<size_t>(-1));
  EXPECT_EQ(ringName(F), "(PadicFlint_7)_20");
}
