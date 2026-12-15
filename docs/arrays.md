# Arrays

Arrays are dynamic by default. They are declared by adding square brackets after the type. Nested arrays are declared by using multiple brackets. By default arrays are stored on the heap.


```
var arr :: int [] is [1, 2, 3, 4]
var n_arr :: int[][] is [[1, 2], [3, 4]]

@print("{arr[1]}") # 2
@print("{n_arr[0][1]}") # 2
```

A fixed size in a type declaration gives the array a constant length. Its elements occupy a flat buffer in the owning arena.

```doxa
var chessboard :: string[8][8] # 8x8 string matrix
var buffer :: int[256] # 256 integers
```

A `const` binding can hold an array literal.

```doxa
const medals is ["gold", "silver", "bronze"]
```

Intrinsic methods such as `@push` and `@pop` change the length of a dynamic array. An index out of bounds or a pop from an empty array causes a [runtime fault](methods.md#runtime-faults).

An array can be copied between fixed and dynamic storage when the element types agree. When a dynamic array is converted to a fixed array, the length must match the declared size. A mismatch raises an [array length fault](methods.md#runtime-faults). For a matrix, the check applies to each row as well.

The compiler rejects unequal fixed lengths at compile time. Dynamic arrays require dynamic rows. Use `int[][]` for a growable matrix or `int[2][2]` for a fixed two-by-two matrix.

Array members of a union use dynamic storage too. For example, a variable of type `int[] | string` can receive an `int[3]` value. The conversion gives the union its own copy.

```doxa
var dyn_arr is [1, 2, 3]
var fixed_arr :: int[3] is dyn_arr
const snapshot is fixed_arr
fixed_arr[0] is 9 # dyn_arr[0] and snapshot[0] are still 1
```

### Performance

Dynamic arrays are allocated from the current scope's arena. Array elements are stored in a single contiguous allocation, and mutations that require dynamic storage conversion copy the element data in bulk. Assigning one array variable to another copies it: the two never share elements (see [memory.md](memory.md)). A fresh array (a literal, a call's result) is moved, not copied. To change an array somewhere else, lend it with `^`: a `^` parameter, or `each n in ^arr` to change its elements in a loop.
