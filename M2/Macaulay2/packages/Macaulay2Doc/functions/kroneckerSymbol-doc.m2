doc ///
  Key
     kroneckerSymbol
    (kroneckerSymbol, ZZ, ZZ)
  Headline
    Kronecker symbol
  Usage
    kroneckerSymbol(a, n)
  Inputs
    a:ZZ
    n:ZZ
  Outputs
    :ZZ -- -1, 0, or 1
  Description
    Text
      The @wikipedia "Kronecker symbol"@ is a function that generalizes the
      notion of quadratic residues. If @VAR "n"@ is an odd prime, then it
      coincides with the @wikipedia "Legendre symbol"@, and if it is odd and
      positive, with the @wikipedia "Jacobi symbol"@.
    Example
      kroneckerSymbol(3, 7) -- Legendre symbol
      kroneckerSymbol(3, 9) -- Jacobi symbol
      kroneckerSymbol(3, 4)
///
