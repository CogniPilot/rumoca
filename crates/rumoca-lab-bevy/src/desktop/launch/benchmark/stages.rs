//! Wall time in each part of Bevy's pipelined renderer, in diagnostic runs only.
use bevy::{
    prelude::*,
    render::{
        Render, RenderApp, RenderSystems,
        renderer::{RenderGraph, RenderGraphSystems},
    },
};
use serde_json::{Value, json};
use std::{
    sync::{Arc, Mutex},
    time::{Duration, Instant},
};

#[derive(Clone, Resource, Default)]
pub(super) struct Stages(Arc<Mutex<Totals>>);

#[derive(Default)]
struct Totals {
    wall: [Duration; 12],
    frames: u64,
}

#[derive(Resource)]
struct Frame {
    last: Instant,
    wall: [Duration; 12],
}

impl Frame {
    fn mark<const I: usize>(mut frame: ResMut<Self>) {
        let now = Instant::now();
        frame.wall[I] = now - frame.last;
        frame.last = now;
    }
}

fn finish(mut frame: ResMut<Frame>, stages: Res<Stages>) {
    let now = Instant::now();
    frame.wall[8] = now - frame.last;
    frame.last = now;
    let mut totals = stages.0.lock().expect("render timings");
    for (sum, value) in totals.wall.iter_mut().zip(frame.wall) {
        *sum += value;
    }
    totals.frames += 1;
}

pub(super) fn install(app: &mut App, stages: Stages) {
    use RenderGraphSystems as G;
    use RenderSystems as S;
    app.sub_app_mut(RenderApp)
        .insert_resource(stages)
        .insert_resource(Frame {
            last: Instant::now(),
            wall: default(),
        })
        .add_systems(
            RenderGraph,
            (
                Frame::mark::<4>.before(G::Begin),
                Frame::mark::<5>.after(G::Render).before(G::Submit),
                Frame::mark::<6>.after(G::Finish),
            ),
        )
        .add_systems(
            Render,
            (
                Frame::mark::<0>.before(S::ExtractCommands),
                Frame::mark::<1>
                    .after(S::PrepareMeshes)
                    .before(S::CreateViews),
                Frame::mark::<2>.after(S::PhaseSort).before(S::Prepare),
                Frame::mark::<9>
                    .after(S::PrepareResources)
                    .before(S::PrepareResourcesBatchPhases),
                Frame::mark::<10>
                    .after(S::PrepareResourcesBatchPhases)
                    .before(S::PrepareResourcesWritePhaseBuffers),
                Frame::mark::<11>
                    .after(S::PrepareResourcesFlush)
                    .before(S::PrepareBindGroups),
                Frame::mark::<3>.after(S::Prepare).before(S::Render),
                Frame::mark::<7>.after(S::Render).before(S::Cleanup),
                finish.after(S::PostCleanup),
            ),
        );
}

impl Stages {
    pub(super) fn reset(&self) {
        *self.0.lock().expect("render timings") = Totals::default();
    }

    pub(super) fn report(&self) -> Value {
        let sample = self.0.lock().expect("render timings");
        if sample.frames == 0 {
            return Value::Null;
        }
        let [
            wait,
            meshes,
            views,
            prepare,
            setup,
            encode,
            submit,
            present,
            cleanup,
            resources,
            batches,
            buffers,
        ] = sample
            .wall
            .map(|d| d.as_secs_f64() * 1000. / sample.frames as f64);
        json!({"betweenFrames":wait, "meshes":meshes,"views":views,
            "resources":resources,"batches":batches,"buffers":buffers,"bindings":prepare,"setup":setup,"encode":encode,"submit":submit,"present":present,"cleanup":cleanup})
    }
}
