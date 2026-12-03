//! The value type of the committer world. Slot vars (globals, upvalues)
//! hold an [`LpcRef`]; payload vars (arrays, mappings) hold their contents
//! directly, keyed by their own var identity.

use std::sync::Arc;

use crate::{
    command::registry::RuleList,
    interpreter::{
        lpc_array::LpcArray,
        lpc_class::LpcClass,
        lpc_mapping::LpcMapping,
        lpc_ref::LpcRef,
        process::{Process, ProgramImage},
    },
    telnet::connection::Connection,
};

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum WorldValue {
    Ref(LpcRef),
    Array(Arc<LpcArray>),
    Mapping(Arc<LpcMapping>),
    Class(Arc<LpcClass>),
    /// The object-space cell: the committed `Process` for one object path.
    /// Held strongly so a committed object stays alive regardless of the
    /// physical `ObjectSpace` map's timing (the physical map is applied after
    /// commit; this entry is what makes the object resolvable in between).
    Process(Arc<Process>),
    /// One object's code and global-cell layout, published atomically.
    Image(Arc<ProgramImage>),
    /// The connection-binding cell on a `Process`: the `Connection` attached
    /// to it, or absent. `Connection` is a socket handle, not an `LpcRef`, so
    /// it is carried here as an identity (as `Process` is) rather than in a
    /// slot. Held strongly so the binding stays alive between an in-transaction
    /// write and the commit that makes it visible; `None` clears the binding.
    Connection(Option<Arc<Connection>>),
    /// A living's rule list: what it can command.
    Rules(RuleList),
    /// A snoop relationship, shared by its two endpoint cells.
    Snoop(Arc<crate::interpreter::snooping::Registration>),
    Socket(Arc<crate::interpreter::sockets::Value>),
    Editor(Arc<crate::interpreter::editor::Editor>),
    EditorSaves(Arc<std::collections::HashSet<std::path::PathBuf>>),
}

impl WorldValue {
    pub(crate) fn ref_of(value: LpcRef) -> Self {
        Self::Ref(value)
    }

    /// The slot value. Slot vars (globals, upvalues) are always the `Ref`
    /// kind; any other world value here is a bug.
    pub(crate) fn lpc_ref(self) -> LpcRef {
        match self {
            Self::Ref(lpc_ref) => lpc_ref,
            Self::Array(_)
            | Self::Class(_)
            | Self::Mapping(_)
            | Self::Process(_)
            | Self::Image(_)
            | Self::Connection(_)
            | Self::Snoop(_)
            | Self::Socket(_)
            | Self::Rules(_)
            | Self::Editor(_)
            | Self::EditorSaves(_) => {
                unreachable!("a payload or identity var read through a slot access")
            }
        }
    }

    /// The value a missing var reads back as: `NULL`, as committed reads see it.
    #[cfg(test)]
    pub(crate) fn null() -> Self {
        Self::Ref(LpcRef::from(0))
    }

    /// The array payload, or `None` for any other kind.
    pub(crate) fn into_array(self) -> Option<Arc<LpcArray>> {
        match self {
            Self::Array(array) => Some(array),
            _ => None,
        }
    }

    pub(crate) fn into_class(self) -> Option<Arc<LpcClass>> {
        match self {
            Self::Class(instance) => Some(instance),
            _ => None,
        }
    }

    /// The mapping payload, or `None` for any other kind.
    pub(crate) fn into_mapping(self) -> Option<Arc<LpcMapping>> {
        match self {
            Self::Mapping(mapping) => Some(mapping),
            _ => None,
        }
    }

    /// The object in an object-space cell, or `None` for any other kind.
    pub(crate) fn into_process(self) -> Option<Arc<Process>> {
        match self {
            Self::Process(process) => Some(process),
            _ => None,
        }
    }

    /// The bound connection, or `None` for an unbound cell or any other kind.
    pub(crate) fn into_connection(self) -> Option<Arc<Connection>> {
        match self {
            Self::Connection(connection) => connection,
            _ => None,
        }
    }

    /// The rule list, or `None` for any other kind.
    pub(crate) fn into_rules(self) -> Option<RuleList> {
        match self {
            Self::Rules(rules) => Some(rules),
            _ => None,
        }
    }
}
