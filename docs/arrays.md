# Arrays

Arrays are dynamic by default. They are declared by adding square brackets after the type. Nested arrays are declared by using multiple brackets. By default arrays are stored on the heap.


```doxa
var arr :: int[] is [1, 2, 3, 4]
var n_arr :: int[][] is [[1, 2], [3, 4]]

@print("{arr[1]}") # 2
@print("{n_arr[0][1]}") # 2
```

A fixed size in a type declaration gives the array a constant length. Its elements occupy a flat buffer in the owning arena.

```doxa
var chessboard :: string[8][8] # 8x8 string matrix
var buffer :: int[256] # 256 integers
```

It holds at most 1,099,511,627,776 (2^40) elements, counting every row's: `int[4000000000][4000000000]` is an error (E6001).

A `const` binding can hold an array literal.

```doxa
const medals is ["gold", "silver", "bronze"]
```

The elements of a `const` array are read-only. `medals[0] is "tin"` is a compile error (E1015), and so is a write through nested indexing such as `grid[0][1] is 5` or to an element's field such as `points[0].x is 5`. A `const` cannot be lent with `^` or resized either. An array held in a [`const` struct](struct.md#constant-structs) is read-only in the same way. A `var` initialised from a `const` array gets its own dynamic copy, which can be changed and grown freely.

### Order of a store

A store evaluates the indexes in its target, then the value, and then finds the
place its path names. So a value whose evaluation replaces the array on the way
there is stored into the new one:

```doxa
var rows is [[1, 2]]

function restart() returns int {
    rows is [[0, 0]]
    return 5
}

entry function main() {
    rows[0][1] is restart()
    @print("{rows}\n")
}
```

<!-- prints -->
```text
[[0, 5]]
```

The same goes for a field, for `+=` and the like, which read the old value first,
for `@push` and `@insert`, and for the struct a method is called on.

### Storage kinds

Doxa tracks three array storage kinds:

- **Dynamic** (`int[]`, the default): heap-backed and growable or shrinkable.
- **Fixed** (`int[N]`): a constant length in a flat buffer in the owning arena.
- **Const literal** (`const x is [...]`): a compile-time literal whose elements
  are read-only. A `const` binding that aliases it keeps the same kind.
  An unsized literal uses the dynamic array header even for scalar elements.
  The compiler enforces the read-only restriction during type checking.

A literal shorter than the fixed array it initializes leaves the remaining
elements at their default; a longer one is a compile error. Struct fields
written with a length follow the same rules as variables.

Dynamic-only builtins — `@push`, `@pop`, `@insert`, `@remove`, `@slice`, and
`@clear` — on a fixed or const literal array are compile errors (E6018).
Element writes into a `const` array, including nested writes, are compile
errors (E1015). A mutable binding initialised from a const literal is re-typed
as dynamic and owns an independent copy.

Conversions copy rather than alias:

- `var dyn :: int[] is literal` (or an inferred `var copy is literal`) copies a
  const literal into fresh dynamic storage.
- `const snapshot is arr` snapshots a `var` array; later writes to `arr` do not
  change `snapshot`.
- `var fixed :: int[N] is dyn` converts dynamic storage to fixed storage; the
  lengths must agree or the program raises a runtime fault.
- `var dyn :: int[] is fixed` materialises fresh dynamic storage, so growing
  `dyn` does not change the fixed source.
- Whole-array assignment copies. Assigning a fixed array declared inside a loop
  to an outer variable copies out of the loop body’s arena, so later
  iterations do not change the outer value.

Intrinsic methods such as `@push` and `@pop` change the length of a dynamic array. An index out of bounds or a pop from an empty array causes a [runtime fault](methods.md#runtime-faults).

An array can be copied between fixed and dynamic storage when the element types agree. When a dynamic array is converted to a fixed array, the length must match the declared size. A mismatch raises an [array length fault](methods.md#runtime-faults). For a matrix, the check applies to each row as well.

The compiler rejects unequal fixed lengths at compile time. Dynamic arrays require dynamic rows. Use `int[][]` for a growable matrix or `int[2][2]` for a fixed two-by-two matrix.

Array members of a union use dynamic storage too. For example, a variable of type `int[] | string` can receive an `int[3]` value. The conversion gives the union its own copy.

An array literal assigned to a union takes the type of the union's array member, so `var xs :: float[] | string is [1, 2]` holds floats. If the union has several array members, the literal keeps its own type and must match one of them.

```doxa
var dyn_arr is [1, 2, 3]
var fixed_arr :: int[3] is dyn_arr
const snapshot is fixed_arr
fixed_arr[0] is 9   # dyn_arr[0] and snapshot[0] are still 1
```

### Concatenation

`a + b` is a new dynamic array holding the elements of `a` and then those of `b`; `a += b` stores it back into `a`. Both sides must have the same element type, though either may be fixed. The elements of an array value are never converted, by `+` or by an assignment, so `int[] + byte[]` is a compile error (`E1003`).

An array literal takes its element type from the array beside it, and each of its elements is checked against that type. Two literals must agree on their own unless an annotation types them both.

```doxa
var floats :: float[] is [1.5]
var ints :: int[] is [1, 2]
floats + [1, 2]                       # [1.5, 1.0, 2.0]
floats + ints                         # ✗ E1003: float[] and int[]
[1] + [2.5]                           # ✗ E1003: int[] and float[]
var joined :: float[] is [1] + [2.5]    # [1.0, 2.5]
```

### Performance

Dynamic arrays are allocated from the current scope's arena. Array elements are stored in a single contiguous allocation, and mutations that require dynamic storage conversion copy the element data in bulk. Assigning one array variable to another copies it: the two never share elements (see [memory.md](memory.md)). A fresh array (a literal, a call's result) is moved, not copied. To change an array somewhere else, lend it with `^`: a `^` parameter, or `each n in ^arr` to change its elements in a loop.
