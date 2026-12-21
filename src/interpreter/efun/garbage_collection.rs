use std::sync::Arc;

use lpc_rs_errors::Result;

use crate::interpreter::{
    VALID_GARBAGE_COLLECTION, apply::valid_apply, efun::efun_context::EfunContext,
    lpc_mapping::LpcMapping, lpc_ref::LpcRef, stm::Effect, vm::gc_requests::Status,
};

pub async fn request_garbage_collection<const N: usize>(
    ctx: &mut EfunContext<'_, N>,
) -> Result<()> {
    let caller = Arc::downgrade(ctx.process());
    let args = [LpcRef::from(caller.clone()), ctx.calling_program()];
    if !valid_apply(
        ctx.task_context(),
        Some(ctx.chain()),
        VALID_GARBAGE_COLLECTION,
        &args,
    )
    .await?
    {
        return Err(ctx.runtime_error("request_garbage_collection: permission denied"));
    }
    let id = ctx.task_context().global_state.gc_requests.mint_id()?;
    ctx.record_effect(Effect::GarbageCollection { id, caller });
    ctx.return_efun_result(id.into());
    Ok(())
}

pub fn query_garbage_collection<const N: usize>(ctx: &mut EfunContext<'_, N>) -> Result<()> {
    let LpcRef::Int(id) = ctx.arg(0) else {
        return Err(ctx.runtime_error("query_garbage_collection: ID must be an int"));
    };
    let requests = &ctx.task_context().global_state.gc_requests;
    let Some(status) = requests.get(id.0, &Arc::downgrade(ctx.process())) else {
        return Ok(());
    };
    let (state, reclaimed) = match status {
        Status::Queued => ("queued", 0),
        Status::Running => ("running", 0),
        Status::Succeeded(reclaimed) => ("succeeded", reclaimed),
        Status::Failed => ("failed", 0),
    };
    ctx.return_mapping(LpcMapping::new(
        [
            ("state".into(), state.into()),
            ("reclaimed".into(), (reclaimed as i64).into()),
        ]
        .into_iter()
        .collect(),
    ));
    Ok(())
}

#[cfg(test)]
mod tests {
    use std::{sync::Arc, time::Duration};

    use crate::{
        interpreter::{
            CommittedReader,
            lpc_ref::LpcRef,
            task::{apply_function::apply_function_by_name, task_template::TaskTemplate},
            vm::{Vm, gc_requests::Status, vm_op::VmOp},
        },
        test_support::{committed_string, test_config},
    };

    async fn vm_with_policy(code: &str) -> Vm {
        let vm = Vm::new(test_config());
        vm.initialize_process_from_code("/secure/master.c", code)
            .await
            .unwrap();
        vm
    }

    #[tokio::test]
    async fn missing_or_refusing_policy_denies_the_request() {
        for policy in ["", "int valid_garbage_collection() { return 0; }"] {
            let vm = vm_with_policy(policy).await;
            let caller = vm
                .initialize_process_from_code(
                    "/caller.c",
                    r#"
                string error;
                void create() { error = catch(request_garbage_collection()); }
            "#,
                )
                .await
                .unwrap()
                .context
                .process;
            assert!(committed_string(&vm, &caller, 0).contains("permission denied"));
            assert_eq!(
                vm.global_state.gc_requests.get(1, &Arc::downgrade(&caller)),
                None
            );
        }
    }

    #[tokio::test]
    async fn an_aborted_transaction_never_publishes_a_request() {
        let vm = vm_with_policy(
            r#"
            int valid_garbage_collection() { return 1; }
            void abort_request() { request_garbage_collection(); throw("abort"); }
        "#,
        )
        .await;
        let master = vm.global_state.object_space.master_object().unwrap();
        let result = apply_function_by_name(
            "abort_request",
            &[],
            master.clone(),
            TaskTemplate::from(vm.global_state.clone()),
            None,
        )
        .await
        .unwrap();
        assert!(result.unwrap_err().to_string().contains("abort"));
        assert_eq!(
            vm.global_state.gc_requests.get(1, &Arc::downgrade(&master)),
            None
        );
    }

    #[tokio::test]
    async fn only_the_requester_can_observe_the_post_commit_collection() {
        let mut vm = vm_with_policy(
            r#"
            int valid_garbage_collection(object caller, string program) {
                return file_name(caller) == "/caller" && program == "/caller.c"
                    && this_player() == caller;
            }
            int visible(int id) { return !!query_garbage_collection(id); }
        "#,
        )
        .await;
        let caller = vm
            .initialize_process_from_code(
                "/caller.c",
                r#"
            int id;
            void create() {
                set_this_player(this_object());
                int *temporary = ({ 42 });
                id = request_garbage_collection();
                if (query_garbage_collection(id)) throw("uncommitted request visible");
            }
            int check() {
                mapping result = query_garbage_collection(id);
                return result["state"] == "succeeded" && result["reclaimed"] > 0;
            }
        "#,
            )
            .await
            .unwrap()
            .context
            .process;
        let state = vm.global_state.clone();
        let id = state.committed_global(&caller, 0u16);
        assert_eq!(id, LpcRef::from(1));
        let owner = Arc::downgrade(&caller);
        assert_eq!(state.gc_requests.get(1, &owner), Some(Status::Queued));
        let template = TaskTemplate::from(state.clone());
        let master = state.object_space.master_object().unwrap();
        assert_eq!(
            apply_function_by_name("visible", &[id], master, template.clone(), None)
                .await
                .unwrap()
                .unwrap(),
            LpcRef::from(0)
        );
        let (result, ()) = tokio::join!(vm.run(), async {
            tokio::time::timeout(Duration::from_secs(10), async {
                while matches!(
                    state.gc_requests.get(1, &owner),
                    Some(Status::Queued | Status::Running)
                ) {
                    tokio::time::sleep(Duration::from_millis(5)).await;
                }
            })
            .await
            .unwrap();
            assert_eq!(
                apply_function_by_name("check", &[], caller, template, None)
                    .await
                    .unwrap()
                    .unwrap(),
                LpcRef::from(1)
            );
            state.tx.send(VmOp::Shutdown(0)).await.unwrap();
        });
        assert_eq!(result.unwrap(), 0);
    }
}
