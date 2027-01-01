# Arithmetic

## Operators

| Operator | Name | Description |
|----------|------|-------------|
| `+` | Addition | Adds two numbers |
| `-` | Subtraction | Subtracts right from left |
| `*` | Multiplication | Multiplies two numbers |
| `**` | Exponentiation | Raises left to the power of right. On `int` and `byte` it is exact; a negative `int` exponent truncates the fraction toward zero (`2 ** -1` is `0`, `(-1) ** -3` is `-1`), and `0 ** -1` overflows |
| `/` | Float division | Always returns `float` |
| `//` | Integer division | Floored division, returns `int` |
| `%` | Modulo | Floored remainder, same sign as divisor |

## Float division (`/`)

Division with `/` always produces a `float` result, regardless of operand types. Integer operands are implicitly promoted to float.

```doxa
10 / 4         # 2.5     (int operands, float result)
10.0 / 2       # 5.0     (mixed types)
-7 / 2         # -3.5    (negative operands)
```

## Integer division (`//`)

Integer division uses **floored** division: the result is rounded toward negative infinity. Floats are rejected as operands.

```doxa
7 // 2         # 3       (positive)
-7 // 2        # -4      (floored toward negative infinity)
7 // -2        # -4
-7 // -2       # 3
```

## Modulo (`%`)

The modulo operator uses **floored** remainder. The result always has the same sign as the divisor. Together with floored integer division, the identity `(a // b) * b + (a % b) == a` holds for all inputs.

```doxa
7 % 2          # 1
-7 % 2         # 1       (same sign as divisor)
7 % -2         # -1
-7 % -2        # -1
```

## Type promotion

Doxa promotes numeric **operands** to a common type before evaluation. This applies to binary operators (`+`, `-`, `*`, `/`, `**`, `%`, `//`) and array literals, but **not** to variable assignment, function arguments, return values, or struct fields.

| Position | Rule |
|---|---|
| **Operator** (e.g. `1 + 2.5`) | Int or byte operands promote to float automatically |
| **Array initializer** (e.g. `float[] is [1, 2.5, 3]`) | A float element makes the array `float[]` wherever it sits; each element is then a value position, so int literals widen and runtime ints need `@float()` |
| **Value position** (assignment, call arg, return) | Only comptime literals are implicit; runtime values require `@float()` |

### Operator promotion

These rules are for numbers. `+` on two arrays [concatenates](arrays.md#concatenation) them and converts no elements.

1. **Float dominance:** If either operand is `float`, or the operator is `/`, the result is `float`.
2. **Int fallback:** If either operand is `int`, the result is `int` (except for `/`).
3. **Byte:** If both operands are `byte`, operations stay in `byte`.

```doxa
1 + 2.5        # 3.5     (int promoted to float)
1 + 2          # 3       (both int)
1 // 2         # 0       (integer division)
1 / 2          # 0.5     (float division, always)
```

### Value position widening

For value positions (assignment, function arguments, return values), int or byte does **not** implicitly widen to float unless the value is a literal written directly in source:

<!-- given
function takesFloat(value :: float) { value? }
-->
```doxa
var x :: float is 60         # allowed: the literal 60 widens to 60.0
takesFloat(60)               # allowed

const LIT is 60
takesFloat(LIT)              # ✗ E1003: a named const, use @float(LIT)

var i :: int is 60
takesFloat(i)                # ✗ E1003: a runtime value, use @float(i)
```

```doxa
var i :: int is 60
var f :: float is i          # ✗ E1003: a runtime value, use @float(i)
```

A literal widens only when the float holds it exactly. Above 2^53 not every int has a float, so `var x :: float is 9007199254740993` is an error (`E1034`) rather than a silent rounding to `9007199254740992.0`; write the float literal you mean instead. A runtime value has no such check, which is why it needs `@float()`.

This rule mirrors how `int` → `byte` already works (comptime literals are allowed; runtime values require `@byte()`). The `@float()` intrinsic converts int, byte, or string values to float.

## Constant expressions

A *constant expression* is a literal, a `const` whose initializer is itself constant, or an operator, a conversion (`@int`, `@float`, `@byte`), `@min`, `@max` or `@floor` applied to those. `@length` of a fixed-size array is constant too. An array size must be a constant expression.

```doxa
const N is 4
const M is N * 3 - 1      # constant
var xs :: int[M // 2]     # a constant size

var n is 4                # a var is never constant
const k is n + 1          # not constant: computed when it runs
```

The compiler computes a constant expression with exactly the program's arithmetic. Where a running program would trap, a constant expression is a compile error instead:

| In a constant expression | Error |
|---|---|
| `int` or `byte` overflow or underflow (`9223372036854775807 + 1`, `0xFF + 0x01`, `0x00 - 0x01`), or `float` overflow (`1.0e308 * 10.0`) | `E1024` |
| `/`, `//` or `%` by zero | `E1036` |
| A power with no real value (`(-8.0) ** 0.5`) | `E1041` |
| `@int` of a float with no `int` value (`@int(1e300)`) | `E1032` |
| `@byte` of a number outside 0–255 | `E1031` |
| `@int`, `@float` or `@byte` of text that names no such number (`@int("abc")`) | `E1037` |

Anything else is not a constant, and the compiler never guesses its value. That includes a `var`, a field, an array element, and a call. Such an expression runs as written.

## Overflow and wrapping

`+`, `-`, `*` and `**` on `int` and `byte`, and unary `-`, fault when the result leaves the type: an `int` is a signed 64-bit integer, a `byte` an unsigned 8-bit one, so `0xFF + 0x01` and `0x00 - 0x01` are faults just as `maxInt() + 1` is (`Integer overflow at <file>:<line>:<column>`, exit 1; see [Runtime faults](methods.md#runtime-faults)). `//` leaves the type in one case, `minInt() // -1`, whose quotient 2^63 has no `int`, and faults the same way; `minInt() % -1` is `0`, as every remainder by -1 is. This holds in every `--opt-mode`. The compiler drops a check only where it proves the result fits.

Modular arithmetic is explicit, through the wrapping operators. `+%`, `-%` and `*%` (and unary `-%x`) wrap modulo 2^64 on `int` and modulo 256 on `byte`, and never fault. They take `int` and `byte` operands only and type like `+`, `-` and `*`; each has a compound form (`+%=`, `-%=`, `*%=`). A wrapping operator costs exactly the bare instruction. Hashes, random number generators, checksums and byte codecs use them:

```doxa
function mix(h :: int, x :: int) returns int {
    return (h +% x) *% 1099511628211
}

const b is 0xFF +% 0x01    # 0x00
```

In a constant expression they wrap too: `0xFF +% 0x01` is `0x00`, not `E1024`.

`std.math` also holds the limits: `maxInt()` / `minInt()`, `maxByte()` / `minByte()`, and `maxFloat()` (the largest finite `float`), `minFloat()` (its negation) and `minNormalFloat()` (the smallest positive normal), and `fmin` and `fmax`, the lesser and the greater of two `float`s. See [Standard Library](stdlib.md#math).

## Division by zero

Dividing by zero is a runtime fault, for `/`, `//` and `%` and for every numeric type (`Division by zero at <file>:<line>:<column>`, exit 1; see [Runtime faults](methods.md#runtime-faults)). `-0.0` is a zero too.

## Floating point

`float` is an IEEE 754 double that is always a finite number: no `float` is infinite or NaN. What would give one of those elsewhere is a fault in Doxa, at the operation that did it and in every `--opt-mode`:

- **Dividing by zero** is `Division by zero`.
- **Overflow**, a result beyond `std.math.maxFloat()` in size, is `Float overflow`.
- **A power with no real value**, such as `(-8.0) ** 0.5`, is `Power has no real value`.
- **Text** that names no finite number (`@float("inf")`, `@float("nan")`, `@float("1e400")`) is `Not a valid float`.
- **Zig code** that returns an infinity or NaN faults at its call ([Zig blocks](zig.md#trust)).

So every `float` equals itself, and any two are ordered. To find the least of some numbers, start from `std.math.maxFloat()`, or from the first of them.

The compiler drops a check only where it proves the result finite. One check may cover several operations; the fault is still reported at the first that failed, before the program prints or changes anything outside itself.

- **Negative zero** is a distinct value that compares equal to `0.0`. Negation keeps its sign: `-0.0` prints `-0.0`.
- **Underflow** is not a fault: a result too small for a `float` rounds to `0.0`.

A float prints as the shortest positional decimal that reads back as the same value, with `.0` on an integral one so it never reads as an `int`: `0.1 + 0.2` prints `0.30000000000000004`, `1.0e10` prints `10000000000.0`.
