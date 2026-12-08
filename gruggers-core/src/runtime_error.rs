//! Defines types necessary for handling runtime errors

use crate::error::SourceSpan;
use crate::ntstring::{NTOsStrPtr, NTStr, NTStrPtr};
use crate::utils::{copy_osstr_as_ntosstr, copy_str, copy_str_as_ntstr};
use allocator_api2::alloc::Allocator;
use allocator_api2::vec::Vec;
use std::ffi::OsStr;
use std::io::Write;

/// This is the maximum time allowed to execute an on function.
/// Backends are allowed to take longer than this time to throw an error.
pub const ON_FN_TIME_LIMIT: u64 = 100; // ms
// pub const ON_FN_TIME_LIMIT: u64 = 2000000; // ms

/// This is the maximum allowed depth of function calls when executing an on function.
/// Backends are allowed to go further than this limit because of optimizations.
pub const MAX_RECURSION_LIMIT: usize = 100;

/// Indicates the kind of runtime error that has occurred
#[repr(u32)]
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum RuntimeErrorKind {
    /// The grug code recursed too many times
    StackOverflow,
    /// The grug code took too long to execute
    TimeLimitExceeded,
    /// A host function triggered an arbitrary error
    HostFnError,
}

/// Contains all data associated with a runtime error in grug
///
/// In order to maintain c compatibility, all string fields are represented as
/// null terminated pointers.
///
/// This error API does not allow for an owned [`RuntimeError`] within safe rust.
///
/// Downstream crates could provide owned versions of the error using an
/// allocator that frees all memory owned by these strings on drop. However,
/// they should seriously consider if this is necessary.
///
/// The `call_stack` field stores a pointer to the entire file text where the
/// frame occurred to make error reporting easier. By default, they are just
/// pointers into already allocated strings, so they do not cause any memory
/// allocations. A naive copy could create a new allocation for each of these
/// strings, which could lead to arbitrarily high memory usage.
#[repr(C)]
pub struct RuntimeError<'a> {
    /// The kind of runtime error
    pub kind: RuntimeErrorKind,
    /// The state of the callstack when the error occurred
    /// This is a best effort guess at the state which may or may not be
    /// deformed due to optimizations
    pub call_stack: &'a [StackFrame<'a>],
    /// The last export function that was called before the error occurred
    pub export_fn_name: NTStrPtr<'a>,
    /// The script path of the last export function that was called.
    /// Must be valid to convert to an OsStr.
    pub script_path: NTOsStrPtr<'a>,
    /// The location the error occurred at
    pub err_span: SourceSpan,
    /// The source line where the error occurred
    pub source_line: &'a str,
    /// A message string that explains the error
    pub error_message: NTStrPtr<'a>,
    /// A string that can be directly printed to the screen. The format of the
    /// error depends on the exact error kind.
    pub error_string: NTStrPtr<'a>,
}

impl<'a> RuntimeError<'a> {
    /// The call_stack must have already been allocated within `a`
    #[track_caller]
	#[expect(clippy::too_many_arguments)]
    pub fn new_error_in<A: Allocator>(
        kind: RuntimeErrorKind,
        call_stack: &'a [StackFrame<'a>],
        export_fn_name: &str,
        script_path: &OsStr,
        err_span: SourceSpan,
        source_text: &str,
        error_message: &str,
        a: &'a A,
    ) -> Self {
        let source_line = copy_str(err_span.get_source_line(source_text), a).trim();

        let error_message = {
            let mut err_message_vec = Vec::new_in(a);
            write!(err_message_vec, "{}\0", error_message)
                .expect("Writing to a vec can never fail");
            // SAFETY: The string is from a formatter which only outputs valid
            // utf8
            NTStr::try_from_str(unsafe { std::str::from_utf8_unchecked(err_message_vec.leak()) })
                .expect("null byte found in error message")
                .as_ntstrptr()
        };

        let error_string = {
            let mut error_string = Vec::new_in(a);
            for stack_frame in call_stack {
                match stack_frame.file_path {
                    // A span whose line is 0 is the frontend's sentinel for a
                    // node with no source position, so there is no position to
                    // print. Host frames are printed the same way.
                    Some(file_path) if stack_frame.span.line != 0 => {
                        writeln!(
                            error_string,
                            "    called from {} ({}:{}:{})",
                            stack_frame.fn_name.to_str(),
                            file_path.display(),
                            stack_frame.span.line,
                            stack_frame.span.get_col(stack_frame.file_text.to_str()),
                        )
                        .expect("Writing into a Vec can never fail");
                    }
                    _ => {
                        writeln!(
                            error_string,
                            "    called from {}",
                            stack_frame.fn_name.to_str(),
                        )
                        .expect("Writing into a Vec can never fail");
                    }
                }
            }
            writeln!(error_string, "Runtime Error: {}", error_message)
                .expect("Writing into a Vec can never fail");

            if err_span.line != 0 {
                write!(error_string, "{} $ {}\0", err_span.line, source_line)
                    .expect("Writing into a Vec can never fail");
            } else {
                // There is no source line to quote, so the text ends after the
                // message instead of printing a `0 $ ...` tail.
                error_string.push(0);
            }
            // SAFETY: The string is from a formatter which only outputs valid
            // utf8
            NTStr::try_from_str(unsafe { std::str::from_utf8_unchecked(error_string.leak()) })
                .expect("null byte found in error message")
                .as_ntstrptr()
        };

        let export_fn_name = copy_str_as_ntstr(export_fn_name, a).as_ntstrptr();
        let script_path = copy_osstr_as_ntosstr(script_path, a).as_ntosstrptr();

        Self {
            kind,
            call_stack,
            export_fn_name,
            script_path,
            err_span,
            source_line,
            error_message,
            error_string,
        }
    }
}

/// Provides information about a single stack frame in a grug execution
#[repr(C)]
#[derive(Copy, Clone, Debug)]
pub struct StackFrame<'a> {
    /// The name of the function being executed
    pub fn_name: NTStrPtr<'a>,
    /// The path to the file relative to the mods directory
    ///
    /// file_path == None (null in c) indicates that this is a host fn frame.
    /// if file_path is none, the span and file text is the span within the last grug script.
    pub file_path: Option<NTOsStrPtr<'a>>,
    /// The location in code where another function was called
    pub span: SourceSpan,
    /// The entire text of the file where the frame occurred
    pub file_text: NTStrPtr<'a>,
}
