//! Software transactional memory implementation

use lpc_rs_core::null_mode::NullMode;
use std::{
    collections::{HashMap, HashSet},
    marker::PhantomData,
    path::{Path, PathBuf},
    sync::{Arc, atomic::AtomicU64},
};

use lpc_rs_core::lpc_path::LpcPath;
use lpc_rs_errors::{LpcError, Result, span::Span};

use crate::{
    command::registry::RuleList,
    interpreter::{
        editor::Editor,
        file_view::{FileMetadata, PendingDirectoryView, PendingEntryView},
        function_type::function_ptr::{FunctionPtr, ResolvedCall},
        lpc_array::LpcArray,
        lpc_class::LpcClass,
        lpc_mapping::LpcMapping,
        lpc_ref::LpcRef,
        object_space::ObjectSpace,
        process::{Process, ProgramImage},
        task::task_template::TaskTemplate,
        task_context::ObjectLookup,
        vm::global_state::GlobalState,
    },
    telnet::connection::Connection,
};

mod admission;
mod backoff;
mod changeset;
mod committer;
mod diagnostics;
mod effects;
mod merge;
mod reclaimer;
mod retry;
mod snapshot;
mod world_value;

pub(crate) use changeset::Changeset;
/// Public API surface re-exports (read-only, for benches/tooling/tests).
pub use committer::CommitterStats;
pub(crate) use committer::{CommitProtocol, Committer, GcPassReply, LiveSnapshot, WorldRoot};
pub use committer::{GcRefused, GcReport};
pub(crate) use diagnostics::{CommitOrigin, Conflict};
pub(crate) use effects::{CallOutSchedule, Effect, PendingFileOp, flush_effects, replace_file};
pub(crate) use merge::MergeOp;
#[cfg(test)]
pub(crate) use retry::AttemptTelemetry;
pub use retry::AttemptTelemetrySnapshot;
pub use retry::CommittedReader;
pub(crate) use retry::{
    AttemptBody, AttemptRunner, commit_changeset, committer_stats, gc_pass, start_txn,
};
#[cfg(test)]
pub(crate) use retry::{RetryStats, run_attempts};
pub(crate) use snapshot::{ObjectChange, Snapshot};
pub(crate) use world_value::WorldValue;

static VAR_ID_COUNT: AtomicU64 = AtomicU64::new(0);
// Stable ID for transactional cells
#[derive(Debug, Copy, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct VarId(u64);

impl VarId {
    pub(crate) fn new() -> Self {
        Self(VAR_ID_COUNT.fetch_add(1, std::sync::atomic::Ordering::Relaxed))
    }

    pub(crate) const fn as_u64(self) -> u64 {
        self.0
    }
}

// _Global_ version counter because this is single-committer.
static VERSION_COUNT: AtomicU64 = AtomicU64::new(0);
#[derive(Debug, Copy, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) struct Version(u64);

impl Version {
    pub(crate) fn new() -> Self {
        Self(VERSION_COUNT.fetch_add(1, std::sync::atomic::Ordering::Relaxed))
    }
}

#[derive(Debug, Clone)]
pub(crate) struct Transaction {
    snapshot: Snapshot,
    changeset: Changeset,
    /// Physical output recorded by this attempt, delivered once after a
    /// successful commit. Dropped with the attempt on conflict, so a
    /// re-run re-records it; never resolved from a cell at flush time.
    effects: Vec<Effect>,
    /// Call outs recorded by this attempt but not yet materialized. A
    /// separate list (not an `Effect`) because materialization needs the
    /// physical `CallOuts` queue at flush time, and cancellation must see
    /// both a recorded-but-unmaterialized call out and one that already
    /// fired-into the queue. Dropped with the attempt on conflict: an
    /// aborted attempt schedules nothing.
    pending_call_outs: Vec<CallOutSchedule>,
    /// Committed call outs this attempt canceled. The queries subtract this
    /// shadow; same lifetime as `pending_call_outs`.
    cancelled_call_outs: HashSet<u64>,
    /// True when this transaction was opened by the committer (a live
    /// attempt) and may be joined by a nested sub-task; false for the fresh
    /// empty one minted for top-level contexts, whose holder must open its
    /// own attempt.
    joinable: bool,
    /// Cancelled nested tasks leave their source locations here before their stacks drop.
    interrupted: Option<InterruptedExecution>,
    compilation: diagnostics::CompilationTiming,
    presence_revision: u64,
    pub(crate) recompile_preparing: bool,
    view: Option<Arc<AuthorityView>>,
}

#[derive(Debug, Clone)]
struct InterruptedExecution {
    span: Option<Span>,
    frames: Vec<String>,
    values: lpc_rs_errors::error_frames::ErrorFrames,
}

impl Transaction {
    pub(crate) fn new(snapshot: Snapshot) -> Self {
        let version = snapshot.version();
        Self {
            snapshot,
            changeset: Changeset::new(version),
            effects: Vec::new(),
            pending_call_outs: Vec::new(),
            cancelled_call_outs: HashSet::new(),
            joinable: true,
            interrupted: None,
            compilation: diagnostics::CompilationTiming::default(),
            presence_revision: 0,
            recompile_preparing: false,
            view: None,
        }
    }

    pub(crate) fn set_origin(&mut self, process: &Process, entry: &str) {
        self.changeset.origin = Some(Arc::new(CommitOrigin::new(process, entry)));
    }

    pub(crate) fn take_compilation_time(&mut self) -> std::time::Duration {
        std::mem::take(&mut self.compilation.elapsed)
    }

    /// Read a slot value (globals, upvalues) — the changeset first, so an
    /// attempt sees its own writes, then the committed world.
    pub(crate) fn read(&mut self, var_id: VarId) -> Option<LpcRef> {
        self.read_value(var_id).map(WorldValue::lpc_ref)
    }

    pub(crate) fn inventory_newest_first(&self) -> bool {
        self.snapshot.inventory_newest_first
    }

    /// Changes that can invalidate arrival participants within this attempt.
    pub(crate) fn presence_revision(&self) -> u64 {
        self.presence_revision
    }

    /// Movement, destruction, and command disabling must invalidate arrival guards.
    pub(crate) fn mark_presence_changed(&mut self) {
        self.presence_revision = self.presence_revision.wrapping_add(1);
    }

    /// Borrow two slot values, tracking the snapshot reads that supply them.
    pub(crate) fn read_pair(&mut self, left: VarId, right: VarId) -> [Option<&LpcRef>; 2] {
        let left = self.slot_in_view(left);
        let right = self.slot_in_view(right);
        let snapshot = &self.snapshot;
        self.changeset
            .read_pair(left, right, |var_id| snapshot.read(var_id))
            .map(|value| {
                value.map(|value| match value {
                    WorldValue::Ref(value) => value,
                    _ => unreachable!("a payload or identity var read through a slot access"),
                })
            })
    }

    /// Read the world value of a var: `Ref` for slots, payload contents for
    /// payload vars. The changeset decides what this attempt sees; the
    /// snapshot only answers its miss, so a var this attempt removed is
    /// never resurrected from the old value the world holds until commit.
    pub(crate) fn read_value(&mut self, var_id: VarId) -> Option<WorldValue> {
        if let Some(image) = self.view.as_ref().and_then(|view| view.images.get(&var_id)) {
            return Some(WorldValue::Image(image.clone()));
        }
        let var_id = self.slot_in_view(var_id);
        let snapshot = &self.snapshot;
        self.changeset.read_value(var_id, || snapshot.read(var_id))
    }

    fn slot_in_view(&self, var_id: VarId) -> VarId {
        self.view
            .as_ref()
            .and_then(|view| view.slots.get(&var_id))
            .copied()
            .unwrap_or(var_id)
    }

    /// Write a slot value to the changeset.
    pub(crate) fn write(&mut self, var_id: VarId, value: LpcRef) {
        let saved = self.slot_in_view(var_id);
        if saved != var_id {
            self.changeset
                .write(saved, WorldValue::ref_of(value.clone()));
        }
        self.changeset.write(var_id, WorldValue::ref_of(value));
    }

    /// Publish a system-object projection inside the accepted committer operation.
    pub(crate) fn publish_system(
        &mut self,
        space: &Arc<ObjectSpace>,
        process: &Arc<Process>,
        insert: bool,
    ) {
        self.track_read(space.system_revision.id);
        self.write(space.system_revision.id, LpcRef::from(0));
        self.changeset
            .system_publications
            .push(changeset::SystemPublication {
                space: space.clone(),
                key: space.process_key(process),
                process: process.clone(),
                insert,
            });
    }

    /// Write an object-space cell into the changeset. The `Process` is held
    /// strongly so the object stays alive between this write and the commit
    /// that makes it resolvable (the physical map is applied after commit).
    pub(crate) fn write_process(&mut self, var_id: VarId, process: Arc<Process>) {
        self.changeset
            .object_changes
            .push(ObjectChange::new(&process, true));
        self.changeset.write(var_id, WorldValue::Process(process));
    }

    pub(crate) fn remove_object(&mut self, var_id: VarId, process: Arc<Process>) {
        self.changeset
            .object_changes
            .push(ObjectChange::new(&process, false));
        self.drop_var(var_id);
    }

    /// Bootstrap objects have no committed identity cell until their first removal.
    pub(crate) fn bootstrap_object_is_live(&self, process: &Process) -> bool {
        if !self.joinable {
            return true;
        }
        let filename = process.filename();
        let key = if filename.starts_with('/') {
            filename
        } else {
            ObjectSpace::with_leading_slash(&filename).into()
        };
        self.snapshot.objects.get(key.as_ref()).map_or_else(
            || process.cell.get().is_none(),
            |current| std::ptr::eq(current.as_ref(), process),
        )
    }

    /// Loaded objects from this snapshot with the attempt's own placements applied.
    pub(crate) fn objects(&mut self) -> impl Iterator<Item = Arc<Process>> {
        self.track_read(self.snapshot.object_membership);
        let mut objects = self.snapshot.objects.clone();
        for change in &self.changeset.object_changes {
            change.apply(&mut objects);
        }
        objects.into_iter().map(|(_, process)| process)
    }

    pub(crate) fn write_image(
        &mut self,
        process: &Process,
        image: Arc<crate::interpreter::process::ProgramImage>,
    ) {
        self.track_read(process.image_cell.id);
        self.changeset
            .write(process.image_cell.id, WorldValue::Image(image));
    }

    /// Record that this attempt removes a var from the world. For an object
    /// cell this is a transactional `destruct`: the cell reads back as absent
    /// to this attempt, and the committer removes it on commit (a concurrent
    /// reader of the cell conflicts and re-runs). A later `write` of the same
    /// var in this attempt cancels the removal.
    pub(crate) fn drop_var(&mut self, var_id: VarId) {
        self.changeset.drop_var(var_id);
    }

    /// Assert that `var_id` is unchanged since this attempt's base version:
    /// a later write to it rejects the commit.
    pub(crate) fn track_read(&mut self, var_id: VarId) {
        self.changeset.track_read(var_id);
    }

    /// Record a merge write: the committer applies `op` to the committed
    /// value at commit time. No read is tracked.
    pub(crate) fn merge(&mut self, var_id: VarId, op: MergeOp) {
        let saved = self.slot_in_view(var_id);
        self.changeset.merge(saved, op);
        if saved != var_id {
            let value = self
                .read_value(saved)
                .expect("authority globals are seeded");
            self.changeset.write(var_id, value);
        }
    }

    /// Whether the cell can take an int merge: it holds an int (or nothing)
    /// as seen by this attempt. The world probe is untracked — tracking it
    /// would re-buy the read the merge exists to avoid; a stale answer is
    /// caught by the committer's type check.
    pub(crate) fn peek_int(&self, var_id: VarId) -> bool {
        let var_id = self.slot_in_view(var_id);
        self.changeset.peek_int(var_id).unwrap_or_else(|| {
            !matches!(
                self.snapshot.peek(var_id),
                Some(value) if !matches!(value, WorldValue::Ref(LpcRef::Int(_)))
            )
        })
    }

    /// Whether this attempt removes the var; a removed cell must not be read
    /// back from the world or the physical map until a re-write cancels it.
    pub(crate) fn is_removed(&self, var_id: VarId) -> bool {
        self.changeset.is_removed(var_id)
    }

    /// Whether committing this attempt would change nothing: no writes,
    /// merges, removals, effects, or call-out records.
    pub(crate) fn is_clean(&self) -> bool {
        !self.changeset.has_changes()
            && self.effects.is_empty()
            && self.pending_call_outs.is_empty()
            && self.cancelled_call_outs.is_empty()
    }

    /// Mint a fresh array cell: a new `VarId` with its contents written into
    /// the changeset. A fresh id is never in the world, so the write can't
    /// conflict; the returned handle is the cell's identity.
    ///
    /// Once committed, the cell keeps its world entry even after the last
    /// `LpcRef` to it is dropped; reclaiming such `VarId`s is the quiescent
    /// pass's job (same class as the destructed-object retention).
    pub(crate) fn mint_array(&mut self, array: LpcArray) -> SVar<LpcArray> {
        let id = SVar::<LpcArray>::new();
        self.changeset
            .write(id.id, WorldValue::Array(Arc::new(array)));
        id
    }

    /// Mint a fresh mapping cell, as in [`mint_array`](Self::mint_array).
    pub(crate) fn mint_mapping(&mut self, mapping: LpcMapping) -> SVar<LpcMapping> {
        let id = SVar::<LpcMapping>::new();
        self.changeset
            .write(id.id, WorldValue::Mapping(Arc::new(mapping)));
        id
    }

    pub(crate) fn mint_class(&mut self, instance: LpcClass) -> SVar<LpcClass> {
        let cell = SVar::new();
        self.changeset
            .write(cell.id, WorldValue::Class(Arc::new(instance)));
        cell
    }

    pub(crate) fn read_class(&mut self, var_id: VarId) -> Option<Arc<LpcClass>> {
        self.read_value(var_id)?.into_class()
    }

    /// Apply a validated update to the attempt's private class payload.
    pub(crate) fn with_class_cow<R>(
        &mut self,
        var_id: VarId,
        f: impl FnOnce(&mut LpcClass) -> R,
    ) -> Result<R> {
        if let Some(own) = self.changeset.written_class_mut(var_id) {
            return Ok(f(Arc::make_mut(own)));
        }
        let current = self
            .read_class(var_id)
            .ok_or_else(|| LpcError::runtime("class is not in this transaction's world"))?;
        let mut clone = (*current).clone();
        let result = f(&mut clone);
        self.changeset
            .write(var_id, WorldValue::Class(Arc::new(clone)));
        Ok(result)
    }

    /// The committed array contents for a cell var, or `None` if the var is
    /// absent from both the changeset and the world.
    pub(crate) fn read_array(&mut self, var_id: VarId) -> Option<Arc<LpcArray>> {
        self.read_value(var_id)?.into_array()
    }

    /// The committed mapping contents for a cell var, or `None` if the var is
    /// absent from both the changeset and the world.
    pub(crate) fn read_mapping(&mut self, var_id: VarId) -> Option<Arc<LpcMapping>> {
        self.read_value(var_id)?.into_mapping()
    }

    /// The committed object for a cell var, or `None` if the var is absent
    /// from both the changeset and the world, or the cell holds a non-object
    /// (e.g. a slot that was written a plain ref). Reading the cell here is
    /// what a transactional `find_object` uses, and it is the read that makes
    /// a concurrent create of this cell conflict and re-run.
    pub(crate) fn read_object(&mut self, var_id: VarId) -> Option<Arc<Process>> {
        self.read_value(var_id)?.into_process()
    }

    pub(crate) fn write_snoop(
        &mut self,
        var_id: VarId,
        registration: Arc<crate::interpreter::snooping::Registration>,
    ) {
        self.changeset
            .write(var_id, WorldValue::Snoop(registration));
    }

    pub(crate) fn write_socket(&mut self, cell: VarId, value: crate::interpreter::sockets::Value) {
        self.changeset
            .write(cell, WorldValue::Socket(Arc::new(value)));
    }

    /// Every command changes a socket cell, preventing the read-only commit path from dropping it.
    pub(crate) fn publish_socket(
        &mut self,
        cell: VarId,
        value: Option<crate::interpreter::sockets::Value>,
        sender: &flume::Sender<crate::interpreter::sockets::SocketCommands>,
        command: crate::interpreter::sockets::SocketCommand,
    ) {
        match value {
            Some(value) => self.write_socket(cell, value),
            None => self.drop_var(cell),
        }
        if let Some(publication) = self
            .changeset
            .socket_publications
            .iter_mut()
            .find(|publication| publication.sender.same_channel(sender))
        {
            publication.commands.push(command);
        } else {
            self.changeset
                .socket_publications
                .push(crate::interpreter::sockets::Publication {
                    sender: sender.clone(),
                    commands: thin_vec::thin_vec![command],
                });
        }
    }

    pub(crate) fn read_editor(&mut self, id: VarId) -> Option<Arc<Editor>> {
        match self.read_value(id)? {
            WorldValue::Editor(editor) => Some(editor),
            _ => None,
        }
    }

    pub(crate) fn write_editor(&mut self, id: VarId, editor: Editor) {
        self.changeset
            .write(id, WorldValue::Editor(Arc::new(editor)));
    }

    fn editor_saves(&mut self, id: VarId) -> Arc<HashSet<PathBuf>> {
        match self.read_value(id) {
            Some(WorldValue::EditorSaves(paths)) => paths,
            _ => Arc::default(),
        }
    }

    pub(crate) fn reserve_editor_save(&mut self, id: VarId, path: &Path) -> bool {
        let mut paths = self.editor_saves(id);
        if paths.contains(path) {
            return false;
        }
        Arc::make_mut(&mut paths).insert(path.to_owned());
        self.changeset.write(id, WorldValue::EditorSaves(paths));
        true
    }

    pub(crate) fn publish_editor_save(
        &mut self,
        save: Arc<crate::interpreter::editor::Publication>,
    ) {
        self.changeset.editor_publications.push(save);
    }

    pub(crate) fn release_editor_save(&mut self, id: VarId, path: &Path) {
        let mut paths = self.editor_saves(id);
        Arc::make_mut(&mut paths).remove(path);
        if paths.is_empty() {
            self.drop_var(id);
        } else {
            self.changeset.write(id, WorldValue::EditorSaves(paths));
        }
    }

    pub(crate) fn bind_connection(
        &mut self,
        process: &Process,
        connection: Option<Arc<Connection>>,
    ) {
        if self
            .read_editor(process.editor.id)
            .is_some_and(|editor| editor.prompt().is_some())
        {
            self.drop_var(process.editor.id);
        }
        self.write_connection(process.connection.id, connection);
    }

    /// Write the connection-binding cell: the `Connection` attached to a
    /// `Process`, or `None` to clear it. The `Connection` is held strongly so
    /// it stays alive between this write and the commit that makes it
    /// visible, as in [`write_process`](Self::write_process).
    pub(crate) fn write_connection(&mut self, var_id: VarId, connection: Option<Arc<Connection>>) {
        self.changeset
            .write(var_id, WorldValue::Connection(connection));
    }

    /// The committed connection in a cell var, or `None` if the var is absent
    /// from both the changeset and the world, or the cell holds a non-connection
    /// value. An in-transaction `write_connection` is visible to this attempt
    /// (changeset first), which is what lets `interactive()` and the like see
    /// an `exec` that has not yet committed.
    pub(crate) fn read_connection(&mut self, var_id: VarId) -> Option<Arc<Connection>> {
        self.read_value(var_id)?.into_connection()
    }

    /// The rule list in a cell var, empty when absent; a tracked read.
    pub(crate) fn read_rules(&mut self, var_id: VarId) -> RuleList {
        self.read_value(var_id)
            .and_then(WorldValue::into_rules)
            .unwrap_or_default()
    }

    /// Copy-on-write the array cell `var_id`. The first write in an attempt
    /// clones the world's contents once into the changeset (that world read
    /// is tracked; an absent cell starts empty); later writes mutate the
    /// attempt's own copy in place (`Arc::make_mut` re-clones only if a
    /// read handed the `Arc` out). The committed world is never mutated in
    /// place. A failing closure leaves no new write, but on the own-copy
    /// path it may already have mutated — callers check before mutating.
    pub(crate) fn with_array_cow(
        &mut self,
        var_id: VarId,
        f: impl FnOnce(&mut LpcArray) -> Result<()>,
    ) -> Result<()> {
        if let Some(own) = self.changeset.written_array_mut(var_id) {
            return f(Arc::make_mut(own));
        }
        let current = self
            .read_value(var_id)
            .and_then(WorldValue::into_array)
            .unwrap_or_else(|| Arc::new(LpcArray::default()));
        let mut clone = (*current).clone();
        f(&mut clone)?;
        self.changeset
            .write(var_id, WorldValue::Array(Arc::new(clone)));
        Ok(())
    }

    /// Copy-on-write the mapping cell `var_id`, as in [`with_array_cow`].
    pub(crate) fn with_mapping_cow(
        &mut self,
        var_id: VarId,
        f: impl FnOnce(&mut LpcMapping) -> Result<()>,
    ) -> Result<()> {
        if let Some(own) = self.changeset.written_mapping_mut(var_id) {
            return f(Arc::make_mut(own));
        }
        let current = self
            .read_value(var_id)
            .and_then(WorldValue::into_mapping)
            .unwrap_or_else(|| Arc::new(LpcMapping::default()));
        let mut clone = (*current).clone();
        f(&mut clone)?;
        self.changeset
            .write(var_id, WorldValue::Mapping(Arc::new(clone)));
        Ok(())
    }

    /// Record a physical side effect for delivery after this attempt commits.
    pub(crate) fn record_effect(&mut self, effect: Effect) {
        self.effects.push(effect);
    }

    /// Whether this attempt has recorded any changes to the file at `server`.
    pub(crate) fn has_pending_file_ops(&self, server: &std::path::Path) -> bool {
        self.effects.iter().any(|e| e.affects_file(server))
    }

    /// This attempt's recorded changes to the file at `server`, in order.
    pub(crate) fn pending_file_ops(&self, server: &std::path::Path) -> Vec<PendingFileOp> {
        self.effects
            .iter()
            .filter_map(|e| e.pending_file_op(server))
            .collect()
    }

    pub(crate) fn bounded_file_ops(
        &self,
        server: &Path,
        limit: usize,
    ) -> std::io::Result<(bool, Vec<PendingFileOp>)> {
        let reset = self.effects.iter().rposition(|effect| {
            effect.affects_file(server)
                && matches!(
                    effect,
                    Effect::WriteFile { .. }
                        | Effect::RemoveFile { .. }
                        | Effect::CreateDir { .. }
                        | Effect::RemoveDir { .. }
                        | Effect::Rename { .. }
                )
        });
        let mut budget = limit;
        let ops = self.effects[reset.unwrap_or(0)..]
            .iter()
            .filter(|effect| effect.affects_file(server))
            .filter_map(|effect| {
                let bytes = match effect {
                    Effect::WriteFile { contents, .. }
                    | Effect::AppendFile { contents, .. }
                    | Effect::ReplaceChars { contents, .. } => contents.len(),
                    Effect::WriteBytes { contents, .. } => contents.len(),
                    _ => 0,
                };
                let Some(remaining) = budget.checked_sub(bytes) else {
                    return Some(Err(std::io::Error::other(
                        "editor pending file data exceeds 1 MiB",
                    )));
                };
                budget = remaining;
                effect.pending_file_op(server).map(Ok)
            })
            .collect::<std::io::Result<_>>()?;
        Ok((reset.is_some(), ops))
    }

    /// Inspect this attempt's size effects without cloning file payloads.
    pub(crate) fn pending_file_metadata(
        &self,
        server: &std::path::Path,
        disk: FileMetadata,
    ) -> Option<FileMetadata> {
        disk.after_effects(&self.effects, server)
    }

    /// Snapshot entry changes without copying file contents or performing IO.
    pub(crate) fn pending_entry_view(&self, server: &std::path::Path) -> PendingEntryView {
        PendingEntryView::new(&self.effects, server)
    }

    /// Snapshot directory membership without copying file contents or performing IO.
    pub(crate) fn pending_directory_view(&self, server: &std::path::Path) -> PendingDirectoryView {
        PendingDirectoryView::new(&self.effects, server)
    }

    /// Record a call out for materialization after this attempt commits. The
    /// physical timer task and queue entry are created only at flush, so an
    /// aborted attempt schedules nothing.
    pub(crate) fn record_call_out(&mut self, schedule: CallOutSchedule) {
        self.pending_call_outs.push(schedule);
    }

    /// The call outs this attempt has recorded (for the transactional query
    /// view).
    pub(crate) fn pending_call_outs(&self) -> &[CallOutSchedule] {
        &self.pending_call_outs
    }

    /// Cancel a call out this attempt recorded, if any. Returns the
    /// milliseconds it had left (its full delay: it has not run yet). A
    /// `None` means the ID is not one of this attempt's pending call outs;
    /// the caller then looks for it among the committed ones.
    pub(crate) fn cancel_pending_call_out(&mut self, id: u64) -> Option<i64> {
        let pos = self
            .pending_call_outs
            .iter()
            .position(|schedule| schedule.id == id)?;
        let schedule = self.pending_call_outs.remove(pos);
        Some(schedule.delay.num_milliseconds())
    }

    /// Cancel a committed call out: record the deferred physical removal
    /// and add the ID to the shadow.
    pub(crate) fn cancel_committed_call_out(&mut self, id: u64) {
        self.cancelled_call_outs.insert(id);
        self.record_effect(Effect::CancelCallOut { id });
    }

    /// Cancel this owner's pending and committed call outs without affecting a replacement.
    pub(crate) fn cancel_process_call_outs(
        &mut self,
        owner: &Arc<Process>,
        committed_ids: impl Iterator<Item = u64>,
    ) {
        let weak = Arc::downgrade(owner);
        self.pending_call_outs
            .retain(|schedule| !schedule.process.ptr_eq(&weak));
        self.cancelled_call_outs.extend(committed_ids);
        self.record_effect(Effect::CancelProcessCallOuts(owner.clone()));
    }

    /// Whether this attempt canceled the committed call out with `id`.
    pub(crate) fn is_cancelled_call_out(&self, id: u64) -> bool {
        self.cancelled_call_outs.contains(&id)
    }

    /// Take out the attempt's recorded side effects for delivery. The
    /// pending call outs are folded in as scheduling effects first. Called
    /// by the retry loop after a successful commit; a rejected attempt's log
    /// is dropped with the attempt instead.
    pub(crate) fn take_effects(&mut self) -> Vec<Effect> {
        for schedule in self.pending_call_outs.drain(..) {
            self.effects.push(Effect::ScheduleCallOut(schedule));
        }
        std::mem::take(&mut self.effects)
    }

    /// Take the changeset out for commit; an empty one at the same version
    /// replaces it.
    pub(crate) fn take_changeset(&mut self) -> Changeset {
        std::mem::replace(&mut self.changeset, Changeset::new(self.snapshot.version()))
    }

    /// Clone the changeset for commit, leaving it in place for reads that
    /// follow the commit through this handle.
    pub(crate) fn clone_changeset(&self) -> Changeset {
        self.changeset.clone()
    }

    /// Validate a failed attempt while discarding all writes and physical publications.
    pub(crate) fn validation_changeset(&self) -> Changeset {
        self.changeset.validation_only()
    }

    /// Commit the changeset and take the effects for delivery.
    pub(crate) async fn commit(
        mut self,
        tx: &flume::Sender<CommitProtocol>,
    ) -> Result<(std::result::Result<(), Conflict>, Vec<Effect>)> {
        let commit = retry::commit_changeset(tx, self.take_changeset()).await?;
        Ok((commit, self.take_effects()))
    }

    /// Dismantle the transaction into its snapshot and changeset.
    #[cfg(test)]
    pub(crate) fn into_parts(self) -> (Snapshot, Changeset) {
        (self.snapshot, self.changeset)
    }
}

/// Old system code and private policy globals used while preparing an update.
#[derive(Debug, Default)]
pub(crate) struct AuthorityView {
    images: HashMap<VarId, Arc<ProgramImage>>,
    slots: HashMap<VarId, VarId>,
}

impl AuthorityView {
    pub(crate) fn pin(&mut self, txn: &TxnHandle, process: &Process, isolate_globals: bool) {
        let image = process.image(txn);
        if isolate_globals {
            txn.with(|t| {
                for index in 0..image.program.num_globals {
                    let slot = image.var_id(index);
                    let saved = VarId::new();
                    let value = t.read(slot).unwrap_or(crate::interpreter::lpc_ref::NULL);
                    t.write(saved, value);
                    self.slots.insert(slot, saved);
                }
            });
        }
        self.images.insert(process.image_cell.id, image);
    }

    pub(crate) fn retained(&self, txn: &TxnHandle, slot: VarId) -> Option<LpcRef> {
        self.slots
            .get(&slot)
            .map(|saved| txn.with(|t| t.read(*saved).unwrap_or(crate::interpreter::lpc_ref::NULL)))
    }
}

/// One top-level task = one transaction. Nested sub-tasks join it by
/// cloning this handle, so a joiner's reads, writes, effects and call outs
/// are the parent's attempt's and ride the parent's single commit.
#[derive(Debug, Clone)]
pub(crate) struct TxnHandle(
    Arc<spin::Mutex<Transaction>>,
    Option<Arc<AuthorityView>>,
    NullMode,
);

impl TxnHandle {
    pub(crate) fn same_transaction(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }

    pub(crate) fn null_mode(&self) -> NullMode {
        self.2
    }

    pub(crate) fn nil(&self) -> LpcRef {
        LpcRef::nil(self.2)
    }

    pub(crate) fn new(txn: Transaction) -> Self {
        let mode = txn.snapshot.null_mode;
        Self(Arc::new(spin::Mutex::new(txn)), None, mode)
    }

    /// Empty, uncommitted transaction (top-level defaults, fresh
    /// contexts). Not joinable: its holder is top-level and must open its
    /// own attempt.
    pub(crate) fn empty() -> Self {
        let mut txn = Transaction::new(Snapshot::new(Version::new(), imbl::HashMap::new()));
        txn.joinable = false;
        Self::new(txn)
    }

    /// Run `f` over the transaction, holding the lock; a nested `with`
    /// from inside `f` spins forever.
    pub(crate) fn with<F, R>(&self, f: F) -> R
    where
        F: FnOnce(&mut Transaction) -> R,
    {
        let mut guard = self.0.lock();
        if let Some(view) = &self.1 {
            let previous = guard.view.replace(view.clone());
            let result = f(&mut guard);
            guard.view = previous;
            result
        } else {
            f(&mut guard)
        }
    }

    pub(crate) fn with_authority(&self, view: Arc<AuthorityView>) -> Self {
        Self(self.0.clone(), Some(view), self.2)
    }

    /// Whether this handle wraps a live attempt that can be joined by a nested task.
    pub(crate) fn joinable(&self) -> bool {
        self.0.lock().joinable
    }

    /// Capture cancelled tasks as they unwind, preserving the innermost location.
    pub(crate) fn record_interruption(
        &self,
        span: Option<Span>,
        mut frames: Vec<String>,
        mut values: lpc_rs_errors::error_frames::ErrorFrames,
    ) {
        self.with(|txn| {
            let span = if let Some(inner) = txn.interrupted.take() {
                frames.extend(inner.frames);
                let mut merged = inner.values;
                merged.prepend(values);
                values = merged;
                inner.span.or(span)
            } else {
                span
            };
            txn.interrupted = Some(InterruptedExecution {
                span,
                frames,
                values,
            });
        });
    }

    /// Attach and consume the trace saved when evaluation was cancelled.
    pub(crate) fn with_interruption(&self, error: LpcError) -> LpcError {
        self.with(|txn| match txn.interrupted.take() {
            Some(trace) => error
                .or_span(trace.span)
                .with_stack_trace(trace.frames)
                .with_error_frames(trace.values),
            None => error,
        })
    }
}

impl Default for TxnHandle {
    fn default() -> Self {
        Self::empty()
    }
}

/// Find the object at `path` in the world seen by `txn`. Bootstrap objects
/// with no cell are found in the physical map. An allocated but empty cell
/// falls back to snapshot membership, so an aborted first removal preserves
/// the object and a committed-but-unflushed removal remains absent.
pub(crate) fn txn_find_object(
    txn: &TxnHandle,
    object_space: &ObjectSpace,
    path: &LpcPath,
) -> ObjectLookup {
    let key = object_space.path_key(path.as_ref());
    if object_space.is_system_key(&key) {
        txn.with(|t| t.track_read(object_space.system_revision.id));
    }
    match object_space.get_cell_id(&key) {
        Some(var_id) => txn.with(|t| {
            if t.is_removed(var_id) {
                return ObjectLookup::Removed;
            }
            match t
                .read_object(var_id)
                .or_else(|| t.snapshot.objects.get(key.as_str()).cloned())
            {
                Some(process) => ObjectLookup::Found(process),
                None => ObjectLookup::NotCreated,
            }
        }),
        None => match object_space.lookup(&key) {
            Some(process) => ObjectLookup::Found(process),
            None => ObjectLookup::NotCreated,
        },
    }
}

/// Insert `process` into the world seen by `txn`: the cell write makes it
/// usable within this transaction, the effect places it in the physical map
/// at commit, and the read-track means two attempts creating one path cannot
/// both commit.
pub(crate) fn txn_insert_process(
    txn: &TxnHandle,
    object_space: &Arc<ObjectSpace>,
    process: &Arc<Process>,
) {
    let key = object_space.process_key(process);
    let var_id = *process.cell.get_or_init(|| object_space.cell_id(&key));
    txn.with(|t| {
        t.track_read(var_id);
        t.write_process(var_id, process.clone());
        if process.is_clone() {
            let clones = process.image_in(t).program.clones.id;
            t.merge(
                clones,
                MergeOp::ArrayAppend(vec![LpcRef::from(Arc::downgrade(process))]),
            );
        }
        if object_space.is_system_key(&key) {
            t.publish_system(object_space, process, true);
        } else {
            t.record_effect(Effect::InsertObject {
                key,
                process: process.clone(),
            });
        }
    });
}

/// Undo a [`txn_insert_process`] on the same `process`: drops its cell and
/// records the matching removal, so for the rest of this attempt it reads as
/// removed rather than never created.
pub(crate) fn txn_undo_insert(
    txn: &TxnHandle,
    object_space: &Arc<ObjectSpace>,
    process: &Arc<Process>,
) {
    let key = object_space.process_key(process);
    let var_id = *process.cell.get_or_init(|| object_space.cell_id(&key));
    txn.with(|t| {
        t.remove_object(var_id, process.clone());
        if process.is_clone() {
            let clones = process.image_in(t).program.clones.id;
            t.merge(
                clones,
                MergeOp::ArrayRemoveValue(LpcRef::from(Arc::downgrade(process))),
            );
        }
        if object_space.is_system_key(&key) {
            t.publish_system(object_space, process, false);
        } else {
            t.record_effect(Effect::RemoveObject {
                key,
                process: process.clone(),
            });
        }
    });
}

/// Resolve `ptr` for a call started outside any task, in its own short-lived
/// transaction: a string receiver not yet loaded is asked of `valid_load`
/// for the pointer's writer, compiled and inserted, committed (with the
/// physical insert flushed) before this returns; a resolution that changed
/// nothing commits nothing. `seat` is the object the resolution runs in
/// until the receiver is known.
pub(crate) async fn resolve_pointer_call(
    gs: &Arc<GlobalState>,
    ptr: &FunctionPtr,
    passed: &[LpcRef],
    seat: Arc<Process>,
    this_player: Option<Arc<Process>>,
    call_out_owner: Option<&Process>,
) -> Result<Option<ResolvedCall>> {
    let mut body = ResolvePointerCallBody {
        gs,
        ptr,
        passed,
        seat,
        this_player,
        call_out_owner,
        txn: None,
        resolved: None,
    };
    let (res, _) = gs.attempt_runner.run(&mut body).await;
    res?;
    Ok(body.resolved)
}

/// One attempt of [`resolve_pointer_call`]: [`FunctionPtr::prepare_call`]
/// in a live transaction, committed only when it changed something.
struct ResolvePointerCallBody<'a> {
    gs: &'a Arc<GlobalState>,
    ptr: &'a FunctionPtr,
    passed: &'a [LpcRef],
    seat: Arc<Process>,
    this_player: Option<Arc<Process>>,
    call_out_owner: Option<&'a Process>,
    txn: Option<TxnHandle>,
    resolved: Option<ResolvedCall>,
}

#[async_trait::async_trait]
impl AttemptBody for ResolvePointerCallBody<'_> {
    fn origin(&self) -> Option<CommitOrigin> {
        Some(CommitOrigin::new(&self.seat, "resolve_callback"))
    }

    fn describe_cell(&self, cell: VarId) -> Option<String> {
        self.txn
            .as_ref()
            .and_then(|txn| txn.with(|txn| txn.describe_cell(&self.gs.object_space, cell)))
    }

    fn take_compilation_time(&mut self) -> std::time::Duration {
        self.txn.as_ref().map_or(std::time::Duration::ZERO, |txn| {
            txn.with(|txn| txn.take_compilation_time())
        })
    }

    fn timeout_ms(&self) -> u64 {
        self.gs.config.max_execution_time
    }

    fn timeout_error(&self) -> LpcError {
        let error = LpcError::runtime(format!(
            "evaluation limit of {}ms has been reached while resolving a callback in {}",
            self.timeout_ms(),
            self.seat.filename()
        ));
        match &self.txn {
            Some(txn) => txn.with_interruption(error),
            None => error,
        }
    }

    async fn begin_attempt(
        &mut self,
        tx: &flume::Sender<CommitProtocol>,
    ) -> Result<Option<LiveSnapshot>> {
        let live = start_txn(tx).await?;
        let txn = TxnHandle::new(Transaction::new(live.inner.clone()));
        txn.with(|txn| txn.set_origin(&self.seat, "resolve_callback"));
        self.txn = Some(txn.clone());

        if self
            .call_out_owner
            .is_some_and(|owner| !owner.is_live(&txn))
        {
            self.resolved = None;
            return Ok(None);
        }

        // The verdict and the create commit together: the apply joins this
        // attempt's transaction.
        let ctx = {
            let mut template = TaskTemplate::from(self.gs.clone());
            template.txn = txn.clone();
            template.set_this_player(self.this_player.clone());
            template.into_task_context(self.seat.clone())
        };
        self.resolved = self
            .ptr
            .prepare_call(self.passed, &ctx, || Ok(None))
            .await?;
        if txn.with(|t| t.is_clean()) {
            return Ok(None);
        }
        self.txn = Some(txn);
        Ok(Some(live))
    }

    async fn commit_phase(
        &mut self,
        tx: &flume::Sender<CommitProtocol>,
        _live: LiveSnapshot,
    ) -> Result<(std::result::Result<(), Conflict>, Vec<Effect>)> {
        let txn = self.txn.take().expect("attempt present until committed");
        let commit = commit_changeset(tx, txn.with(|t| t.take_changeset())).await?;
        Ok((commit, txn.with(|t| t.take_effects())))
    }

    async fn deliver(&mut self, effects: Vec<Effect>) -> Result<()> {
        flush_effects(self.gs, effects).await;
        Ok(())
    }
}

/// Identity cell for one transactional slot (a global or an upvalue cell).
/// The slot owns only its [`VarId`]; the *committed value* lives only in
/// the committer's world.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SVar<T> {
    /// The slot's stable identity in the committer's world.
    pub id: VarId,
    _phantom: PhantomData<T>,
}

impl<T> Default for SVar<T> {
    fn default() -> Self {
        Self::new()
    }
}

impl<T> SVar<T> {
    /// Mint a fresh slot identity.
    pub(crate) fn new() -> Self {
        Self {
            id: VarId::new(),
            _phantom: PhantomData,
        }
    }
}

#[cfg(test)]
mod tests;
