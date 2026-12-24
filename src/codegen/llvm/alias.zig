//! Alias metadata (`!tbaa`): what a load or store may touch, told to LLVM so
//! that it need not reload an array's length and data pointer after every
//! element store, and can then drop the bounds checks that repeat.
//!
//! Three kinds of access carry a tag, and LLVM takes two accesses with
//! different tags to touch different memory:
//!
//! - `header`: a field of an `ArrayHeader`. The emitter reads them and writes
//!   one, the length, where a `@push` finds room; every other write is the
//!   runtime's, inside calls LLVM cannot see into.
//! - `element`: an element of an array's buffer, dynamic or fixed, which is an
//!   allocation of its own.
//! - `slot`: a binding's own storage, an alloca or a global, reached by name
//!   or through a `^` ref.
//!
//! An access with no tag may touch anything, so leaving one off is always
//! safe. A wrong tag is a silent miscompile above `-O0`. Before changing what
//! the emitter does, keep these true, or drop the tag:
//!
//! - A ref never points at an element, a field or a header. An `each` element
//!   lent as `^` goes through a temporary slot (`lower/calls.zig`).
//! - A fixed array's slot holds a pointer to its buffer, never the buffer.
//! - Memory an arena takes back changes kind only inside a runtime call. An
//!   arena operation emitted inline, or a runtime declaration with a `memory`
//!   attribute, would let LLVM move an access past the change.

/// Appended to a load or store, after any `align`.
pub const header = ", !tbaa !4";
pub const element = ", !tbaa !5";
pub const slot = ", !tbaa !6";

/// The metadata the tags name. Debug metadata is numbered from `node_count`.
pub const nodes =
    \\
    \\!0 = !{!"doxa"}
    \\!1 = !{!"header", !0, i64 0}
    \\!2 = !{!"element", !0, i64 0}
    \\!3 = !{!"slot", !0, i64 0}
    \\!4 = !{!1, !1, i64 0}
    \\!5 = !{!2, !2, i64 0}
    \\!6 = !{!3, !3, i64 0}
    \\
;

pub const node_count = 7;
