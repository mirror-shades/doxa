const mb = 1024 * 1024;
pub const MAX_SOURCE_FILE_BYTES: usize = 1 * mb;

pub const DOXA_EXTENSION = ".doxa";
pub const DEFAULT_CACHE_DIR = ".doxa-cache";

pub const EXIT_CODE_USAGE: u8 = 1;
pub const MAX_LSP_FILE_BYTES: usize = 4 * mb;

/// The deepest nesting of expressions, blocks, type expressions and string
/// placeholders a file may have: Clang's default bracket depth, far past
/// hand-written code.
pub const MAX_NESTING = 256;
