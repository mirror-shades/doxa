# Structs

Since Doxa has a tightly limited number of types, structs are useful for modeling more complex data. Structs are based on composition to avoid pitfalls inherent to inheritance. Fields, functions, and methods are all private unless marked `public`.

Struct instantiation **always** requires a `$` sigil prefix. An identifier followed by `{` without `$` is always parsed as an implicit match expression — never as a struct literal.

## Example

```doxa
struct Point {
    x :: int, # unless marked public, fields are private
    y :: int,

    public id :: int,

    public function New(x :: int, y :: int) returns Point { # functions are static
        return $Point { # note the $ prefix
            x is x,
            y is y,
            id is 0,
        }
    }

    function safeSub(a :: int, b :: int) returns int { # private: callable only inside Point
        const result is a - b
        if result > 255 or result < 0 then return -1
        return result
    }

    public method getDelta() returns int { # a method has a receiver, `this`
        return Point.safeSub(this.x, this.y)
    }
}

const p is Point.New(5, 2)
p.getDelta()? # 3
```

A literal sets every field once, in any order. The values are evaluated in the
order the literal writes them, whatever order the struct declares its fields in.

```doxa
struct Span { public start :: int, public length :: int }

var calls is ""
function traced(name :: string, value :: int) returns int {
    calls += name
    return value
}

const span is $Span { length is traced("l", 5), start is traced("s", 2) }
@print("{calls}\n")   # ls
```

## Visibility

A private member belongs to its struct alone:

- A private field is read and written only through `this` (`this.x`), so only
  in the struct's own methods.
- A private method is called only through `this` (`this.reset()`).
- A private function is called through `this` or through the type
  (`Point.safeSub(...)`) from inside the struct.
- A struct literal may set a private field only inside the struct, so a struct
  with private fields is built by its own functions.

Nothing else reaches a private member — not other structs in the same file, and
not module-level functions. A struct's function has no `this`; only a method
does.

## Composition

```doxa
struct Animal {
    public name :: string,
}

struct Dog {
    # Composition instead of inheritance
    animal :: Animal,
    breed :: string,

    public function new(name :: string, breed :: string) returns Dog {
        return $Dog {
            animal is $Animal { name is name },
            breed is breed,
        }
    }

    public method bark() {
        @print("{this.animal.name} says woof!\n")
    }
}

const dog is Dog.new("Spot", "Labrador")
dog.bark() # Spot says woof!
```

## Alias parameters

A method, or a struct's function, takes `^` parameters as any function does
([alias.md](alias.md)):

```doxa
struct Reader {
    public data :: int[],
    public pos :: int,

    public method next(^out :: int) returns tetra {
        if this.pos >= @length(this.data) then return false
        out is this.data[this.pos]
        this.pos += 1
        return true
    }
}

var reader is $Reader { data is [4, 5], pos is 0 }
var value is 0
while reader.next(^value) { @print("{value}\n") }
```

`this` already reaches the struct in place, so the struct itself cannot be lent
to its own method: `reader.merge(^reader)` is an error (E3006).

## Constant structs

A `const` struct never changes after its declaration. Assigning to one of its
fields, at any depth, is a compile error (E1015), and so is calling a method
that changes `this`, directly or through another method. Methods that only read
are fine. Copy the struct into a `var` to change it; the original keeps its
values.

```doxa
struct Point { public x :: int, public y :: int, }

const origin is $Point { x is 0, y is 0 }
origin.x is 1        # ✗ E1015
var moved is origin
moved.x is 1         # origin.x is still 0
```

## Default values

A struct declared without an initializer starts with every field at its
default: `0`, `0.0`, `""`, `false`, an empty array, a nested struct's own
defaults, and a union's first type. Each element of a fixed array of structs
starts the same way.

```doxa
struct Point { public x :: int, public label :: string }

var p :: Point         # { x: 0, label: "" }
var ps :: Point[3]     # three of them
```

Enums and groups have no default, so a struct that holds one must be
initialized (E1030). An array field written with a length, such as `int[3]`,
is a fixed array: it starts with that many elements, each at its default, and
keeps that length. In a `var`, its elements can change, but `@push`, `@pop` and
the other resizing builtins are rejected (E6018). One written without a length
starts empty and can grow.

A struct may hold itself only through an array without a length or a union, and
it cannot be the union's first type: otherwise its default would never end
(E2034).

```doxa
struct Node {
    public value :: int,
    public next :: nothing | Node,   # starts as nothing
    public children :: Node[],       # starts empty
}
```

## Storage

A struct's fields are stored together, in the current scope's arena, or in the function's stack frame for a small one that nothing keeps ([Memory](memory.md)). Assigning a struct held by another name copies it, so a write through one name is never seen through the other; a fresh struct (a `$` literal, a call's result) is moved, not copied. Sharing is written with `^` (see [alias.md](alias.md)).
