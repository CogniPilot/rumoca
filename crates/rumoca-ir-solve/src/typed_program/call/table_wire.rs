//! The wire form of a pure-call table: its construction inputs, with each
//! body written once. An independent invocation writes no body; it names its
//! declared source (`body_source`), and replay issues it as a clone of that
//! owner (`table_replay`). The table's own serde is the complete form, in
//! which every owner writes its body, for the views and digests that read a
//! body by owner. Each form has the one reader that matches its writer.

use super::table_replay::{TableDocument, TableForm, replay_table};
use super::*;
use serde::Deserializer;
use serde::ser::{SerializeStruct, Serializer};

/// A checked pure-call table in its wire form ([`SolvePureCallTable::to_wire`]).
#[derive(Debug, Clone)]
pub struct SolvePureCallTableWire(SolvePureCallTable);

impl SolvePureCallTable {
    /// This table in its wire form.
    #[must_use]
    pub fn to_wire(&self) -> SolvePureCallTableWire {
        SolvePureCallTableWire(self.clone())
    }

    /// The table a wire document was replayed into.
    #[must_use]
    pub fn from_wire(wire: SolvePureCallTableWire) -> Self {
        wire.0
    }
}

impl Serialize for SolvePureCallTableWire {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let table = &self.0;
        let mut wire = serializer.serialize_struct("SolvePureCallTable", 5)?;
        wire.serialize_field("arithmetic", &table.arithmetic)?;
        wire.serialize_field("recursion", &table.recursion)?;
        wire.serialize_field("forms", &table.forms)?;
        wire.serialize_field("groups", &table.groups)?;
        wire.serialize_field("owners", &WrittenOwners(&table.owners))?;
        wire.end()
    }
}

impl<'de> Deserialize<'de> for SolvePureCallTableWire {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        replay_table(TableDocument::deserialize(deserializer)?, TableForm::Wire)
            .map(Self)
            .map_err(serde::de::Error::custom)
    }
}

struct WrittenOwners<'table>(&'table [SolvePureCallOwner]);

impl Serialize for WrittenOwners<'_> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.collect_seq(self.0.iter().map(WrittenOwner))
    }
}

/// One owner's construction inputs: its body, unless it is an independent
/// invocation of an earlier declared owner.
struct WrittenOwner<'table>(&'table SolvePureCallOwner);

impl Serialize for WrittenOwner<'_> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let owner = self.0;
        let invocation = owner.invoked_source().is_some();
        let mut wire =
            serializer.serialize_struct("SolvePureCallOwner", 7 - usize::from(invocation))?;
        wire.serialize_field("id", &owner.id)?;
        wire.serialize_field("identity", &owner.identity)?;
        wire.serialize_field("inputs", &owner.inputs)?;
        wire.serialize_field("outputs", &owner.outputs)?;
        if !invocation {
            wire.serialize_field("body", &owner.body.wire_inputs())?;
        }
        wire.serialize_field("body_source", &owner.body_source)?;
        wire.serialize_field("provenance", &owner.provenance)?;
        wire.end()
    }
}
