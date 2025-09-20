--- status: moved December 2020

doc ///
Node
  Key
    inverse
  Headline
    compute the inverse

Node
  Key
    (inverse, Matrix)
    (inverse, MutableMatrix)
    (inverse, RingMap)
  Usage
    inverse f
  Inputs
    f:{Matrix,MutableMatrix,RingMap}
  Outputs
    :{Matrix,MutableMatrix,RingMap}
      the inverse of @TT "f"@
  SourceCode
    (inverse, Matrix)
  Subnodes
    InverseMethod
///

doc ///
  Key
    (inverse, ZZ, ZZ)
  Headline
    compute the inverse modulo an integer
  Usage
    inverse(m, n)
  Inputs
    m:ZZ
    n:ZZ
  Outputs
    :ZZ -- the inverse of @VAR "m"@ modulo @VAR "n"@
  Description
    Text
      This returns the integer @VAR "x"@ such that $mx\equiv 1\pmod
      n$.  if such an @VAR "x"$ exists.  The inverse exists exactly
      when @VAR "m"@ and @VAR "n"$ are coprime.  If they are not, then
      an error is raised.  The result is normalized to lie in the
      range $\{0,\ldots,n - 1\}$.
    Example
      inverse(3, 7)
      (3 * oo) % 7
    Description
      When $n = 1$, the return value is defined to be 0, since all congruences
      are trivial modulo 1.
    Example
      inverse(5, 1)
///

undocumented methods InverseMethod
document {
    Key => InverseMethod,
    Headline => "compute reciprocals",
    TT "InverseMethod", " -- a key used under which is stored a method for computing multiplicative inverses.",
    PARA{},
    "Internal routines for computing powers call upon that method when the exponent is negative.",
    EXAMPLE ///
        code QQ.InverseMethod
        code CC.InverseMethod
	R = QQ[x];
	f = map(R, R, {2*x})
        RingMap.InverseMethod f
    ///
}
