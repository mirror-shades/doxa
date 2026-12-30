# Groups

A **group** gives one name to a set of existing enums, structs and other groups,
so that a function can accept or return "one of these" as a single type. Where a
[union](unions.md) lists its members wherever it is written, a group is declared
once:

<!-- given
function find(path :: string) returns string | Error {
    if path == "" then return IOError.NotFound
    return path
}
-->
```doxa
enum IOError { NotFound, Denied }
enum ParseError { BadToken, EndOfFile }
struct ConfigError { public key :: string, }

public group Error { IOError, ParseError, ConfigError }

const text is find("") as string else "missing"
```

A group has no default value, so a variable of one needs an initializer
(`E1030`). See also [union defaults](unions.md#default-behavior).

## Declaring a group

Members are separated by commas or line breaks. Each is named as any type is,
through its module where it has one (`errs.IOError`). A member must be a declared
enum, struct or group (`E2025`), and a group has at least one.

A group may hold another group, whose members it takes as its own. A type that
arrives by two routes is one member.

```doxa
enum IOError { NotFound, Denied }
enum CommonError { Cancelled }
struct ConfigError { public key :: string, }

group CoreError { IOError, CommonError }
group AppError {
    CoreError      # adds IOError and CommonError
    ConfigError
}
```

A group cannot hold itself, directly or through another group (`E1003`).

## Naming a member

A group creates no values of its own. `Error.IOError.NotFound` is another way to
write `IOError.NotFound`, and its type is `IOError`. A variant only one enum of
the group has can be named directly, as `Error.NotFound`:

```doxa
enum IOError { NotFound, Denied }
enum AuthError { Denied, Expired }
group Error { IOError, AuthError }

const a is Error.IOError.NotFound
const b is Error.NotFound          # only IOError has a NotFound
const c is Error.Denied            # ✗ E1039: IOError and AuthError both have one
const d is Error.AuthError.Denied
@print("{a == b}\n")
```

Two members may have the same name when they come from different modules. That
name then reaches neither through the group (`E1039`); use the member's own path,
such as `fs.Dir.OpenError.NotDir`. Only the variants of enum members count toward
`Group.Variant`, so a struct sharing a variant's name makes nothing ambiguous.

A group declared in another module is reached through it, as `errs.Error.NotFound`.

## Widening and narrowing

A value of a member type goes wherever the group is expected. So does a value of
another group, if this one holds all of its members: a group is the union of its
members, and its name adds nothing to the type.

The other way is always explicit, with `as` or `match`:

```doxa
enum IOError { NotFound, Denied }
struct FileError { public path :: string, }
group Error { IOError, FileError }

function open(path :: string) returns string | Error {
    if path == "" then return IOError.NotFound            # widens to Error
    if path == "/" then return $FileError { path is path }
    return "ok"
}

const failed :: Error is IOError.Denied
failed as IOError then {
    @print("an IOError: {failed}\n")
} else {
    @print("something else: {failed}\n")
}
```

<!-- prints -->
```text
an IOError: .Denied
```

In a union, a group stands for its members: `string | Error` above is the same
type as `string | IOError | FileError`. Narrowing it to `Error` gives back the
value that went in.

## Comparing

A group value compares, with `==` and `!=`, to a value of one of its members. Two
values of different member types are never equal, so comparing them is an error:

```doxa
enum IOError { NotFound, Denied }
enum ParseError { BadToken, EndOfFile }
group Error { IOError, ParseError }

const e :: Error is IOError.NotFound
@print("{e == IOError.NotFound} {e == Error.IOError.Denied}\n")

const never is IOError.NotFound == ParseError.BadToken   # ✗ E1016
```

## Matching

An arm names a member, one variant of an enum member, or all of them with `.*`. A
struct member may bind its fields:

```doxa
enum IOError { NotFound, Denied }
enum CommonError { Cancelled, Busy }
struct FileError { public path :: string, }
group Error { IOError, CommonError, FileError }

function describe(err :: Error) returns string {
    return match err {
        Error.IOError.NotFound then "not found",
        IOError.Denied then "denied",                 # the group's name is optional
        CommonError.* then "common {err}",            # err is a CommonError here
        Error.FileError { path } then "file {path}",
    }
}

@print("{describe(IOError.NotFound)}\n")
@print("{describe(CommonError.Busy)}\n")
@print("{describe($FileError { path is "a.txt" })}\n")
```

<!-- prints -->
```text
not found
common .Busy
file a.txt
```

A match on a group covers every variant of every enum member and every struct
member, or ends in `else` (`E1033`).

In a match on a union that holds a group, an arm may name the group, a member of
it, or a variant. The first arm that fits is taken, so put the narrower ones
first:

```doxa
enum IOError { NotFound, Denied }
enum CommonError { Cancelled, Busy }
group Error { IOError, CommonError }

function show(result :: string | Error) {
    match result {
        string then @print("text {result}\n"),
        Error.IOError.* then @print("input or output {result}\n"),
        Error then @print("another error {result}\n"),
    }
}
```

## Representation

A group value is laid out as a union is: a number saying which member it holds,
then the value itself.
