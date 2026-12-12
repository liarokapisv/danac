//! Typed indices into flat vectors. Every HIR entity lives in an `Arena`
//! and is referred to by an `Idx`; analyses store their results in an
//! `ArenaMap` (a dense side table) keyed by the same index.

use std::fmt;
use std::marker::PhantomData;

pub struct Idx<T> {
    raw: u32,
    _ty: PhantomData<fn() -> T>,
}

impl<T> Idx<T> {
    pub fn index(self) -> usize {
        self.raw as usize
    }
    fn new(raw: usize) -> Self {
        Idx {
            raw: raw as u32,
            _ty: PhantomData,
        }
    }
}

impl<T> Clone for Idx<T> {
    fn clone(&self) -> Self {
        *self
    }
}
impl<T> Copy for Idx<T> {}
impl<T> PartialEq for Idx<T> {
    fn eq(&self, other: &Self) -> bool {
        self.raw == other.raw
    }
}
impl<T> Eq for Idx<T> {}
impl<T> PartialOrd for Idx<T> {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}
impl<T> Ord for Idx<T> {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.raw.cmp(&other.raw)
    }
}
impl<T> std::hash::Hash for Idx<T> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.raw.hash(state)
    }
}
impl<T> fmt::Debug for Idx<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let name = std::any::type_name::<T>()
            .rsplit("::")
            .next()
            .unwrap_or("?");
        write!(f, "{name}#{}", self.raw)
    }
}

pub struct Arena<T> {
    items: Vec<T>,
}

impl<T> Default for Arena<T> {
    fn default() -> Self {
        Arena { items: Vec::new() }
    }
}

impl<T: fmt::Debug> fmt::Debug for Arena<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_map().entries(self.iter()).finish()
    }
}

impl<T> Arena<T> {
    pub fn alloc(&mut self, item: T) -> Idx<T> {
        self.items.push(item);
        Idx::new(self.items.len() - 1)
    }
    pub fn len(&self) -> usize {
        self.items.len()
    }
    pub fn is_empty(&self) -> bool {
        self.items.is_empty()
    }
    pub fn iter(&self) -> impl Iterator<Item = (Idx<T>, &T)> {
        self.items.iter().enumerate().map(|(i, t)| (Idx::new(i), t))
    }
    pub fn ids(&self) -> impl Iterator<Item = Idx<T>> + use<T> {
        (0..self.items.len()).map(Idx::new)
    }
}

impl<T> std::ops::Index<Idx<T>> for Arena<T> {
    type Output = T;
    fn index(&self, idx: Idx<T>) -> &T {
        &self.items[idx.index()]
    }
}

impl<T> std::ops::IndexMut<Idx<T>> for Arena<T> {
    fn index_mut(&mut self, idx: Idx<T>) -> &mut T {
        &mut self.items[idx.index()]
    }
}

/// A dense side table: one value per arena entry.
#[derive(Debug, Clone)]
pub struct ArenaMap<K, V> {
    values: Vec<V>,
    _key: PhantomData<fn() -> K>,
}

impl<K, V: Clone> ArenaMap<K, V> {
    pub fn filled(arena: &Arena<K>, value: V) -> Self {
        ArenaMap {
            values: vec![value; arena.len()],
            _key: PhantomData,
        }
    }
}

impl<K, V> std::ops::Index<Idx<K>> for ArenaMap<K, V> {
    type Output = V;
    fn index(&self, idx: Idx<K>) -> &V {
        &self.values[idx.index()]
    }
}

impl<K, V> std::ops::IndexMut<Idx<K>> for ArenaMap<K, V> {
    fn index_mut(&mut self, idx: Idx<K>) -> &mut V {
        &mut self.values[idx.index()]
    }
}
