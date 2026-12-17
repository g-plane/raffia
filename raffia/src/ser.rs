use serde::{Serialize, Serializer};
use std::{alloc::Allocator, ops::Deref};

pub fn serialize_vec<T, A, S>(value: &Vec<T, A>, serializer: S) -> Result<S::Ok, S::Error>
where
    T: Serialize,
    A: Allocator,
    S: Serializer,
{
    serializer.collect_seq(value)
}

pub fn serialize_opt_vec<T, A, S>(
    value: &Option<Vec<T, A>>,
    serializer: S,
) -> Result<S::Ok, S::Error>
where
    T: Serialize,
    A: Allocator,
    S: Serializer,
{
    match value {
        Some(value) => serializer.serialize_some(&**value),
        None => serializer.serialize_none(),
    }
}

pub fn serialize_box<T, S>(value: &T, serializer: S) -> Result<S::Ok, S::Error>
where
    T: Deref,
    T::Target: Serialize,
    S: Serializer,
{
    value.deref().serialize(serializer)
}
