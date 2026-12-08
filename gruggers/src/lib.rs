#![doc = include_str!("../README.md")]
// #![deny(warnings)]
// #![deny(missing_docs)]
#![allow(clippy::single_char_add_str, clippy::bool_comparison)]

pub mod backend;
mod frontend;
mod grir;

mod mod_api;
pub mod serde;
pub mod state;

pub mod arena;
pub mod capi;
mod xar;

mod async_fs;
mod cachemap;
pub mod error;
mod own_ptr;
mod shared_vec;
mod type_storage;
mod watcher;

mod pal;

static VARIABLE_INFERENCE: bool = false;

pub use gruggers_core::ast;
pub use gruggers_core::types;

pub use frontend::{CompileSettings, get_mod_name};

pub use gruggers_core::nt;
pub use gruggers_core::ntstring;

// TODO: JIT Backend
// TODO: Experiment with variable type inference
// TODO: Debugger interface
// TODO: Specify grug's string lifetimes.
// TODO: Outline Debugger implementation
// TODO: Replace custom errors in serde.rs with Error
// TODO: Standard Library
// 		- Vec
// 		- Box
// 		- HashMap
// TODO: replace quotes (') in errors with backticks (`)
// TODO: (WIP) README and docs for gruggers
// TODO: (WIP) Debug info to backends

// MIT LICENSE
//
// Copyright (c) 2026 NikhilNathanael

// Permission is hereby granted, free of charge, to any person obtaining a copy of
// this software and associated documentation files (the “Software”), to deal in
// the Software without restriction, including without limitation the rights to
// use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies
// of the Software, and to permit persons to whom the Software is furnished to do
// so, subject to the following conditions:

// The above copyright notice and this permission notice shall be included in all
// copies or substantial portions of the Software.

// THE SOFTWARE IS PROVIDED “AS IS”, WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
// AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
// LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
// OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
// SOFTWARE.
