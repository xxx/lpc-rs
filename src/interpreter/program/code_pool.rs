use std::{
    cell::Cell,
    collections::HashMap,
    hash::BuildHasher,
    sync::{Arc, Weak},
};

use lpc_rs_core::{RegisterSize, lpc_path::LpcPath, register::RegisterVariant};
use lpc_rs_errors::{LpcError, Result};
use lpc_rs_function_support::{constant::LpcConstant, program_function::ProgramFunction};
use parking_lot::Mutex;

use super::{FunctionScope, Program};

/// Shares completed code and inherited scopes without keeping them alive.
#[derive(Debug, Default)]
pub struct CodePool {
    entries: Mutex<Entries>,
    #[cfg(test)]
    before_scope_replacement: Option<std::sync::Barrier>,
}

/// A declaration region in the coordinates used by a function's code.
#[derive(Debug, Clone, Eq, PartialEq)]
pub(crate) struct GlobalRegion {
    pub filename: Arc<LpcPath>,
    pub base: RegisterSize,
    pub count: RegisterSize,
}

#[derive(Debug)]
struct PublishedCode {
    code: Weak<ProgramFunction>,
    layout: Arc<[GlobalRegion]>,
}

#[derive(Debug, Default)]
struct Entries {
    functions: HashMap<u64, Vec<PublishedCode>>,
    scopes: HashMap<Arc<LpcPath>, Weak<FunctionScope>>,
    publications: usize,
}

impl CodePool {
    pub(crate) fn parent_scope(&self, parent: &Program) -> Arc<FunctionScope> {
        let scope = FunctionScope::for_parent(parent);
        let mut state = self.entries.lock();
        let mut slot = state.scopes.entry(parent.filename.clone()).or_default();
        while let Some(old) = slot.upgrade() {
            let checked = slot.clone();
            drop(state);
            if *old == scope {
                return old;
            }
            drop(old);
            #[cfg(test)]
            if let Some(barrier) = &self.before_scope_replacement {
                barrier.wait();
            }

            // Only a concurrent replacement needs another comparison.
            state = self.entries.lock();
            slot = state.scopes.entry(parent.filename.clone()).or_default();
            if slot.ptr_eq(&checked) {
                break;
            }
        }
        let published = Arc::new(scope);
        *slot = Arc::downgrade(&published);
        published
    }

    pub(crate) fn publish(
        &self,
        code: ProgramFunction,
        layout: Arc<[GlobalRegion]>,
    ) -> Result<Arc<ProgramFunction>> {
        let globals = layout
            .last()
            .map_or(0, |r| usize::from(r.base) + usize::from(r.count));
        let invalid = Cell::new(false);
        let check = |register| {
            if let RegisterVariant::Global(reg) = register
                && usize::from(reg.index()) >= globals
            {
                invalid.set(true);
            }
            register
        };
        for instruction in &code.instructions {
            instruction.map_registers(check);
            if let lpc_rs_asm::instruction::Instruction::Cast(_, index, _)
            | lpc_rs_asm::instruction::Instruction::Guard(_, index)
            | lpc_rs_asm::instruction::Instruction::ClassConst(index, _) = instruction
                && usize::from(index.0) >= code.types.len()
            {
                return Err(LpcError::bug(
                    "instruction type is outside its defining type table",
                ));
            }
        }
        for instruction in &code.instructions {
            if let lpc_rs_asm::instruction::Instruction::ClassConst(index, _) = instruction {
                let lpc_rs_core::lpc_type::LpcType::Class(id, false) =
                    code.types[usize::from(index.0)]
                else {
                    return Err(LpcError::bug("constructor requires a scalar class type"));
                };
                if code.class_scope.get(id).is_none() {
                    return Err(LpcError::bug("constructor class has no defining view"));
                }
            }
        }
        for register in code
            .arg_lists
            .iter()
            .flatten()
            .map(|arg| arg.register())
            .chain(code.arg_locations.iter().copied())
        {
            check(register);
        }
        if invalid.get() {
            return Err(LpcError::bug(
                "function global is outside its defining layout",
            ));
        }
        let mut state = self.entries.lock();
        state.publications = state.publications.wrapping_add(1);
        if state.publications.is_multiple_of(256) {
            state.scopes.retain(|_, scope| scope.strong_count() != 0);
            state.functions.retain(|_, bucket| {
                bucket.retain(|code| code.code.strong_count() != 0);
                !bucket.is_empty()
            });
        }
        let entries = &mut state.functions;
        let hash = entries.hasher().hash_one((
            code.prototype.filename.to_string(),
            &code.prototype.name,
            code.prototype.span,
            code.instructions.len(),
        ));
        let bucket = entries.entry(hash).or_default();
        bucket.retain(|code| code.code.strong_count() != 0);
        for old in bucket.iter().filter(|old| old.layout == layout) {
            if let Some(old) = old.code.upgrade()
                && equivalent(&old, &code)
            {
                return Ok(old);
            }
        }
        let code = Arc::new(code);
        bucket.push(PublishedCode {
            code: Arc::downgrade(&code),
            layout,
        });
        Ok(code)
    }
}

fn equivalent(left: &ProgramFunction, right: &ProgramFunction) -> bool {
    left == right
        && left
            .constants
            .iter()
            .zip(&right.constants)
            .all(|(left, right)| match (left, right) {
                (LpcConstant::Float(a), LpcConstant::Float(b)) => {
                    a.into_inner().to_bits() == b.into_inner().to_bits()
                }
                _ => true,
            })
}

#[cfg(test)]
mod tests {
    use lpc_rs_asm::instruction::Instruction;
    use lpc_rs_core::lpc_type::LpcType;
    use lpc_rs_function_support::function_prototype::FunctionPrototypeBuilder;

    use super::*;

    fn function(value: f64) -> ProgramFunction {
        let prototype = FunctionPrototypeBuilder::default()
            .name("f")
            .filename(lpc_rs_core::lpc_path::LpcPath::in_game("/test.c".into()))
            .return_type(LpcType::Float(false))
            .build()
            .unwrap();
        let mut code = ProgramFunction::new(prototype, 0);
        code.push_instruction(Instruction::Ret, None);
        code.constants.push(LpcConstant::Float(value.into()));
        code
    }

    #[test]
    fn different_class_views_do_not_share_otherwise_identical_code() {
        use lpc_rs_core::class::{ClassDefinition, ClassField, ClassId, ClassScope};

        let pool = CodePool::default();
        let mut code = function(1.0);
        let scope = |field: &str| {
            Arc::new(ClassScope {
                definitions: vec![Arc::new(ClassDefinition {
                    id: ClassId {
                        source: "/record.h".into(),
                        name: "record".into(),
                    },
                    fields: vec![ClassField {
                        name: field.into(),
                        type_: LpcType::Int(false),
                    }]
                    .into_boxed_slice(),
                })]
                .into_boxed_slice(),
                ..ClassScope::default()
            })
        };
        code.class_scope = scope("x");
        let old = pool.publish(code.clone(), Arc::default()).unwrap();
        code.class_scope = scope("y");
        let new = pool.publish(code, Arc::default()).unwrap();
        assert!(!Arc::ptr_eq(&old, &new));
    }

    #[test]
    fn different_cast_type_tables_do_not_share_code() {
        let pool = CodePool::default();
        let mut a = function(1.0);
        a.types.push(LpcType::Int(false));
        let mut b = a.clone();
        b.types[0] = LpcType::String(false);
        let first = pool.publish(a, Arc::default()).unwrap();
        let second = pool.publish(b, Arc::default()).unwrap();
        assert!(!Arc::ptr_eq(&first, &second));
    }

    #[test]
    fn a_cast_cannot_refer_outside_its_defining_type_table() {
        let pool = CodePool::default();
        let mut code = function(1.0);
        code.instructions = vec![Instruction::Cast(
            lpc_rs_core::register::Register(0).as_local(),
            lpc_rs_asm::instruction::TypeIndex(0),
            lpc_rs_core::register::Register(0).as_local(),
        )];
        assert!(
            pool.publish(code, Arc::default())
                .unwrap_err()
                .to_string()
                .contains("instruction type is outside")
        );
    }

    #[test]
    fn equal_publications_share_code_without_pinning_it() {
        let pool = CodePool::default();
        let a = pool.publish(function(1.0), Arc::default()).unwrap();
        let b = pool.publish(function(1.0), Arc::default()).unwrap();
        assert!(Arc::ptr_eq(&a, &b));
        let weak = Arc::downgrade(&a);
        drop((a, b));
        assert!(weak.upgrade().is_none());
        let c = pool.publish(function(1.0), Arc::default()).unwrap();
        assert_eq!(c.constants, function(1.0).constants);
    }

    #[test]
    fn hash_collisions_do_not_merge_different_constants() {
        let pool = CodePool::default();
        let a = pool.publish(function(1.0), Arc::default()).unwrap();
        let b = pool.publish(function(2.0), Arc::default()).unwrap();
        assert!(!Arc::ptr_eq(&a, &b));
        assert_ne!(a.constants, b.constants);
    }

    #[test]
    fn matching_code_requires_the_same_defining_layout() {
        let pool = CodePool::default();
        let layout = |name: &str| -> Arc<[GlobalRegion]> {
            vec![GlobalRegion {
                filename: Arc::new(LpcPath::in_game(name.into())),
                base: 0,
                count: 1,
            }]
            .into()
        };
        let first = layout("/first.c");
        let a = pool.publish(function(1.0), first.clone()).unwrap();
        let b = pool.publish(function(1.0), layout("/second.c")).unwrap();
        let again = pool.publish(function(1.0), first).unwrap();
        assert!(!Arc::ptr_eq(&a, &b));
        assert!(Arc::ptr_eq(&a, &again));
    }

    #[test]
    fn signed_zero_is_preserved_even_when_numeric_equality_matches() {
        let pool = CodePool::default();
        let a = pool.publish(function(0.0), Arc::default()).unwrap();
        let b = pool.publish(function(-0.0), Arc::default()).unwrap();
        assert!(!Arc::ptr_eq(&a, &b));
        let LpcConstant::Float(value) = b.constants[0] else {
            panic!("a float");
        };
        assert!(value.into_inner().is_sign_negative());
    }

    #[test]
    fn concurrent_publications_converge_on_one_body() {
        let pool = CodePool::default();
        std::thread::scope(|scope| {
            let publications: Vec<_> = (0..8)
                .map(|_| scope.spawn(|| pool.publish(function(7.0), Arc::default()).unwrap()))
                .collect();
            let functions: Vec<_> = publications
                .into_iter()
                .map(|t| t.join().unwrap())
                .collect();
            assert!(functions.iter().all(|f| Arc::ptr_eq(f, &functions[0])));
        });
    }
    #[test]
    fn constructors_require_a_scalar_class_and_a_visible_definition() {
        use lpc_rs_asm::instruction::TypeIndex;
        use lpc_rs_core::{class::ClassId, lpc_type::LpcType, register::Register};
        let id = ClassId {
            source: ustr::ustr("/record.h"),
            name: ustr::ustr("record"),
        };
        for target in [
            LpcType::Int(false),
            LpcType::Class(id, true),
            LpcType::Class(id, false),
        ] {
            let mut code = function(1.0);
            code.types = vec![target];
            code.instructions = vec![Instruction::ClassConst(
                TypeIndex(0),
                Register(0).as_local(),
            )];
            assert!(CodePool::default().publish(code, Arc::default()).is_err());
        }
    }

    #[test]
    fn concurrent_compilers_share_the_replacement_for_a_live_scope() {
        let pool = CodePool {
            before_scope_replacement: Some(std::sync::Barrier::new(2)),
            ..CodePool::default()
        };
        let mut parent = Program::new("/parent.c");
        let previous = pool.parent_scope(&parent);
        parent
            .unmangled_functions
            .insert("f".into(), function(1.0).into());

        std::thread::scope(|scope| {
            let peer = scope.spawn(|| pool.parent_scope(&parent));
            let replacement = pool.parent_scope(&parent);
            assert_ne!(previous, replacement);
            assert!(Arc::ptr_eq(&replacement, &peer.join().unwrap()));
        });
    }

    #[test]
    fn pruning_releases_unused_scope_entries_but_keeps_live_ones() {
        let pool = CodePool::default();
        let parent = Program::new("/parent.c");
        let retained = pool.parent_scope(&parent);
        let other = pool.parent_scope(&Program::new("/temporary.c"));
        let weak = Arc::downgrade(&other);
        drop(other);
        assert!(weak.upgrade().is_none());

        for _ in 0..256 {
            pool.publish(function(7.0), Arc::default()).unwrap();
        }
        assert_eq!(pool.entries.lock().scopes.len(), 1);
        assert!(Arc::ptr_eq(&retained, &pool.parent_scope(&parent)));
    }

    #[test]
    fn periodic_pruning_keeps_live_code_and_reclaims_dead_buckets() {
        let pool = CodePool::default();
        let retained = pool.publish(function(7.0), Arc::default()).unwrap();
        for index in 0..1024 {
            let mut transient = function(1.0);
            transient.prototype = FunctionPrototypeBuilder::default()
                .name(format!("temporary_{index}"))
                .filename(transient.prototype.filename.clone())
                .return_type(LpcType::Float(false))
                .build()
                .unwrap();
            drop(pool.publish(transient, Arc::default()).unwrap());
        }
        let again = pool.publish(function(7.0), Arc::default()).unwrap();
        assert!(Arc::ptr_eq(&retained, &again));
        assert!(pool.entries.lock().functions.len() < 512);
    }
}
