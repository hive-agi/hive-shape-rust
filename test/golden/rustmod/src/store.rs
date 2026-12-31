//! A store, twice over.
//!
//! `save` and `get` are declared on BOTH `Memory` and `Null`, and `Memory`
//! declares `save` a second time through the `Store` trait. Any id scheme
//! that addresses a declaration by bare name collapses those four into one,
//! so this file is the counterexample the refs tests are built on.

use std::collections::HashMap;

/// What a store can do.
pub trait Store {
    fn save(&mut self, key: String, value: String);
    fn get(&self, key: &str) -> Option<String>;
}

/// A store that keeps everything.
pub struct Memory {
    items: HashMap<String, String>,
}

impl Memory {
    pub fn new() -> Self {
        Memory {
            items: HashMap::new(),
        }
    }

    /// The inherent `save`, distinct from the trait one below.
    pub fn save(&mut self, key: String, value: String) {
        self.items.insert(key, value);
    }

    pub fn get(&self, key: &str) -> Option<String> {
        self.items.get(key).cloned()
    }

    pub fn len(&self) -> usize {
        self.items.len()
    }

    pub fn is_empty(&self) -> bool {
        self.items.is_empty()
    }
}

impl Default for Memory {
    fn default() -> Self {
        Memory::new()
    }
}

impl Store for Memory {
    fn save(&mut self, key: String, value: String) {
        self.items.insert(key, value);
    }

    fn get(&self, key: &str) -> Option<String> {
        self.items.get(key).cloned()
    }
}

/// A store that keeps nothing.
pub struct Null;

impl Null {
    pub fn save(&mut self, _key: String, _value: String) {}

    pub fn get(&self, _key: &str) -> Option<String> {
        None
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn memory_round_trips() {
        let mut m = Memory::new();
        m.save("k".to_string(), "v".to_string());
        assert_eq!(m.get("k"), Some("v".to_string()));
    }

    #[test]
    fn null_forgets() {
        let mut n = Null;
        n.save("k".to_string(), "v".to_string());
        assert_eq!(n.get("k"), None);
    }
}
