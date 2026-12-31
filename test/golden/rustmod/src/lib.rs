//! The golden crate: the smallest module that still has a name declared more
//! than once, which is what makes the index and refs answers testable.

pub mod store;

pub use store::{Memory, Null, Store};

/// The crate's one free function.
pub fn describe() -> &'static str {
    "rustmod"
}
