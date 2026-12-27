//! Which `error.Kind` a Zig error is, for every module of the library, so an
//! error means the same wherever it comes from. `docs/stdlib.md` publishes the
//! table ("Errors"). A module that needs another kind for one returns another
//! error, as `std.file` returns `BadPathName` for an empty path.

/// `error.Kind`'s variants. The bridge matches them by name, so their order
/// here means nothing and a name `Kind` lacks does not compile.
pub const Kind = error{ Other, NotFound, AccessDenied, InvalidInput, Timeout, Unsupported, AlreadyExists, Closed, Unreachable };

/// `err` is an `anyerror`, for which Zig accepts any name below.
/// `test/test_std_error.zig` passes the set the library can return, for which
/// Zig refuses a name that is not in it.
pub fn kindOf(err: anytype) Kind {
    return switch (err) {
        error.FileNotFound,
        error.CurrentDirUnlinked,
        => error.NotFound,

        error.AccessDenied,
        error.PermissionDenied,
        => error.AccessDenied,

        // Paths.
        error.BadPathName,
        error.NameTooLong,
        error.NotDir,
        error.IsDir,
        error.InvalidExe,
        // Text.
        error.InvalidUtf8,
        error.InvalidWtf8,
        error.SyntaxError,
        error.UnexpectedEndOfInput,
        error.DuplicateField,
        // URLs and hosts.
        error.UnexpectedCharacter,
        error.InvalidFormat,
        error.InvalidHostName,
        error.InvalidPort,
        error.UriMissingHost,
        // Other arguments.
        error.InvalidHandle,
        error.Overflow,
        error.UnknownHttpMethod,
        error.HttpHeadersInvalid,
        error.InvalidArgument,
        error.InvalidEnvironment,
        => error.InvalidInput,

        error.Timeout,
        => error.Timeout,

        error.Unsupported,
        error.OperationUnsupported,
        error.OpcodeNotSupported,
        error.UnsupportedUriScheme,
        => error.Unsupported,

        error.PathAlreadyExists,
        => error.AlreadyExists,

        error.Closed,
        error.HttpConnectionClosing,
        error.ConnectionResetByPeer,
        error.BrokenPipe,
        => error.Closed,

        error.ConnectionRefused,
        error.UnknownHostName,
        // No name server answered, as when the machine is offline.
        error.NameServerFailure,
        error.NoAddressReturned,
        error.NetworkUnreachable,
        error.HostUnreachable,
        error.NetworkDown,
        => error.Unreachable,

        else => error.Other,
    };
}
