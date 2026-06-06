-- tests for lazy evaluation

-- basic: side effect does not fire until the value is accessed
x = 0
y = lazy (x = x + 1; 42)
assert Equation(x, 0)
assert Equation(y, 42)
assert Equation(x, 1)

-- memoization: side effect fires exactly once on repeated access
x = 0
y = lazy (x = x + 1; 42)
assert Equation(y, 42)
assert Equation(y, 42)
assert Equation(x, 1)

-- lazy inside a list: not forced at construction time
x = 0
t = {lazy (x = x + 1; 42)}
assert Equation(x, 0)
assert Equation(t#0, 42)
assert Equation(x, 1)

-- binary arithmetic with a lazy argument
assert Equation(2 + lazy 3, 5)
assert Equation(lazy 2 + 3, 5)
assert Equation(lazy 2 + lazy 3, 5)

-- unary operator
assert Equation(- lazy 3, -3)

-- class of an unforced lazy is the class of its value
assert Equation(class lazy 42, ZZ)
assert Equation(class lazy "hello", String)

-- string conversion forces the lazy
assert Equation(toString lazy 42, "42")

-- local variable
x = 0
f = () -> (
    y := lazy (x = x + 1; 42);
    assert Equation(x, 0);
    v := y;
    assert Equation(x, 1);
    v)
assert Equation(f(), 42)

-- error is memoized: the side effect fires only once even if accessed multiple times
x = 0
y = lazy (x = x + 1; error "oops")
assert Equation(x, 0)
try y else null
assert Equation(x, 1)
try y else null
assert Equation(x, 1)
