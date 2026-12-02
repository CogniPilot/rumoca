//! The one place a declaration's identity is minted.
//!
//! A [`DefId`] is derived from what the declaration is, never from when it was
//! met: the same declaration has the same id in every session, on every
//! machine, whatever else the tree holds. Two different declarations never
//! share an id: a collision is recorded and fails the resolve.

use rumoca_core::DefId;
use std::collections::HashMap;

/// What kind of declaration a name is. A user class named like a builtin, or a
/// component named like a class, is a different declaration.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum DeclarationKind {
    Builtin,
    Class,
    Component,
}

impl DeclarationKind {
    fn tag(self) -> u8 {
        match self {
            Self::Builtin => 1,
            Self::Class => 2,
            Self::Component => 3,
        }
    }
}

/// The tag of a loop or comprehension iterator, apart from every
/// [`DeclarationKind::tag`].
const ITERATOR_TAG: u8 = 4;

/// What an id was minted for.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Declared {
    /// The `ordinal`-th declaration of `qualified_name` as `kind` (0 unless a
    /// name is declared twice).
    Named {
        kind: DeclarationKind,
        qualified_name: String,
        ordinal: u32,
    },
    /// The `ordinal`-th iterator declared in `class`, in traversal order.
    Iterator {
        class: DefId,
        ordinal: u32,
        name: String,
    },
}

impl Declared {
    fn id(&self) -> DefId {
        match self {
            Self::Named {
                kind,
                qualified_name,
                ordinal,
            } => Fnv::new()
                .bytes([kind.tag()])
                .bytes(ordinal.to_le_bytes())
                .bytes(qualified_name.bytes())
                .id(),
            Self::Iterator {
                class,
                ordinal,
                name,
            } => Fnv::new()
                .bytes([ITERATOR_TAG])
                .bytes(class.index().to_le_bytes())
                .bytes(ordinal.to_le_bytes())
                .bytes(name.bytes())
                .id(),
        }
    }

    fn describe(&self) -> String {
        match self {
            Self::Named {
                kind,
                qualified_name,
                ordinal,
            } => format!("{kind:?} `{qualified_name}` (declaration {ordinal})"),
            Self::Iterator {
                class,
                ordinal,
                name,
            } => format!("iterator `{name}` ({ordinal} in {class})"),
        }
    }
}

/// 64-bit FNV-1a, the workspace's content hash for identities (as
/// `SourceId::from_source_name`).
struct Fnv(u64);

impl Fnv {
    fn new() -> Self {
        Self(0xcbf2_9ce4_8422_2325)
    }

    fn bytes(mut self, bytes: impl IntoIterator<Item = u8>) -> Self {
        for byte in bytes {
            self.0 ^= u64::from(byte);
            self.0 = self.0.wrapping_mul(0x0000_0100_0000_01b3);
        }
        self
    }

    /// The id: the hash, and never 0 (`DefId(0)` is the unset identity).
    fn id(self) -> DefId {
        DefId::new(self.0.max(1))
    }
}

/// Every identity minted for one tree.
#[derive(Debug, Default)]
pub(crate) struct Identities {
    minted: HashMap<DefId, Declared>,
    /// Iterators minted so far, per enclosing class.
    iterators: HashMap<DefId, u32>,
    /// Pairs of different declarations whose ids collided, as text.
    collisions: Vec<(String, String)>,
}

impl Identities {
    /// The identity of `qualified_name` declared as `kind`.
    pub(crate) fn named(&mut self, kind: DeclarationKind, qualified_name: &str) -> DefId {
        self.mint(|ordinal| Declared::Named {
            kind,
            qualified_name: qualified_name.to_string(),
            ordinal,
        })
    }

    /// The identity of the next iterator `name` declared in `class`.
    pub(crate) fn iterator(&mut self, class: DefId, name: &str) -> DefId {
        let ordinal = self.iterators.entry(class).or_default();
        let declared = Declared::Iterator {
            class,
            ordinal: *ordinal,
            name: name.to_string(),
        };
        *ordinal += 1;
        self.record(declared)
    }

    /// The pairs of different declarations whose ids collided since the last
    /// call. Any pair fails the resolve; each still got an id of its own, so
    /// nothing was merged.
    pub(crate) fn take_collisions(&mut self) -> Vec<(String, String)> {
        std::mem::take(&mut self.collisions)
    }

    /// Hold `id` for a declaration no source declares, so a test can make the
    /// next declaration that hashes to `id` collide.
    #[cfg(test)]
    pub(crate) fn hold(&mut self, id: DefId) {
        self.minted.insert(
            id,
            Declared::Named {
                kind: DeclarationKind::Builtin,
                qualified_name: "held by a test".to_string(),
                ordinal: 0,
            },
        );
    }

    /// Mint the first declaration `at(ordinal)` not minted yet: a name
    /// declared again is the next ordinal of the same declaration.
    fn mint(&mut self, at: impl Fn(u32) -> Declared) -> DefId {
        let mut ordinal = 0;
        loop {
            let declared = at(ordinal);
            if self.minted.get(&declared.id()) != Some(&declared) {
                return self.record(declared);
            }
            ordinal += 1;
        }
    }

    /// Record `declared` under its id. If a different declaration already
    /// holds that id, note the collision and give `declared` the next free
    /// id, so the two stay distinct until the resolve is refused.
    fn record(&mut self, declared: Declared) -> DefId {
        let mut id = declared.id();
        if let Some(holder) = self.minted.get(&id) {
            self.collisions
                .push((holder.describe(), declared.describe()));
            while self.minted.contains_key(&id) {
                id = DefId::new(id.index().wrapping_add(1).max(1));
            }
        }
        self.minted.insert(id, declared);
        id
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_identity_depends_only_on_what_is_declared() {
        let mut first = Identities::default();
        let mut second = Identities::default();
        second.named(DeclarationKind::Class, "Unrelated");
        second.named(DeclarationKind::Component, "Unrelated.x");
        assert_eq!(
            first.named(DeclarationKind::Class, "P.M"),
            second.named(DeclarationKind::Class, "P.M")
        );
    }

    #[test]
    fn a_kind_a_name_and_a_repeat_each_give_a_different_identity() {
        let mut ids = Identities::default();
        let builtin = ids.named(DeclarationKind::Builtin, "Real");
        let class = ids.named(DeclarationKind::Class, "Real");
        let component = ids.named(DeclarationKind::Component, "Real");
        let again = ids.named(DeclarationKind::Class, "Real");
        let other = ids.named(DeclarationKind::Class, "Integer");
        let all = [builtin, class, component, again, other];
        for (index, id) in all.iter().enumerate() {
            assert_ne!(id.index(), 0);
            assert!(!all[..index].contains(id), "{all:?}");
        }
        assert!(ids.take_collisions().is_empty());
    }

    #[test]
    fn an_iterator_is_identified_by_its_class_its_order_and_its_name() {
        let mut ids = Identities::default();
        let class = ids.named(DeclarationKind::Class, "M");
        let other_class = ids.named(DeclarationKind::Class, "N");
        let first = ids.iterator(class, "i");
        let second = ids.iterator(class, "i");
        let elsewhere = ids.iterator(other_class, "i");
        assert_ne!(first, second);
        assert_ne!(first, elsewhere);
        assert!(ids.take_collisions().is_empty());
        // The same class in another tree gives the same iterator identities.
        let mut again = Identities::default();
        let class = again.named(DeclarationKind::Class, "M");
        assert_eq!(again.iterator(class, "i"), first);
        assert_eq!(again.iterator(class, "i"), second);
        // A renamed iterator is another declaration.
        let mut renamed = Identities::default();
        let class = renamed.named(DeclarationKind::Class, "M");
        assert_ne!(renamed.iterator(class, "j"), first);
    }

    /// A real collision cannot be constructed, so the record step is driven
    /// directly: a second, different declaration for a held id is noted, and
    /// the two still get different ids.
    #[test]
    fn two_declarations_with_one_id_are_a_recorded_collision_and_stay_distinct() {
        let mut ids = Identities::default();
        let held = Declared::Named {
            kind: DeclarationKind::Class,
            qualified_name: "A".to_string(),
            ordinal: 0,
        };
        let id = ids.record(held.clone());
        // Plant another declaration under the id `B` hashes to.
        let colliding = Declared::Named {
            kind: DeclarationKind::Class,
            qualified_name: "B".to_string(),
            ordinal: 0,
        };
        ids.minted.insert(colliding.id(), held);
        let taken = colliding.id();
        let other = ids.record(colliding);
        assert_ne!(other, id);
        assert_ne!(
            other, taken,
            "the colliding declaration replaced the holder"
        );
        let collisions = ids.take_collisions();
        assert_eq!(collisions.len(), 1);
        assert!(collisions[0].1.contains("`B`"));
    }
}
