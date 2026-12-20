"""Play a saved benchmark checkpoint in a local browser."""

import argparse
import os
from pathlib import Path


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("task")
    parser.add_argument("checkpoint", type=Path)
    parser.add_argument("--port", type=int, default=8080)
    args = parser.parse_args()
    checkpoint = args.checkpoint.resolve(strict=True)

    os.environ["MUJOCO_GL"] = "disable"
    os.environ["WANDB_MODE"] = "disabled"
    os.environ["CUDA_VISIBLE_DEVICES"] = ""
    os.environ.setdefault("OMP_NUM_THREADS", "1")

    import mujoco
    import viser
    from mjlab.scene import Scene
    from mjlab.scripts import play
    from mjlab.viewer.viser.scene import MjlabViserScene

    base_viewer = play.ViserPlayViewer
    server = viser.ViserServer(host="127.0.0.1", port=args.port, label="MicroDuck checkpoints")
    server.scene.set_up_direction("+z")
    loading = server.gui.add_markdown("Loading checkpoint playback. The scene below shows the initial pose.")

    preview_config = play.load_env_cfg(args.task, play=True)
    preview_config.scene.num_envs = 1
    preview_model = Scene(preview_config.scene, device="cpu").compile()
    preview_data = mujoco.MjData(preview_model)
    if preview_model.nkey:
        mujoco.mj_resetDataKeyframe(preview_model, preview_data, 0)
    mujoco.mj_forward(preview_model, preview_data)
    preview = MjlabViserScene(server, preview_model, num_envs=1)
    preview.update_from_mjdata(preview_data)

    @server.on_client_connect
    def set_camera(client):
        client.camera.position = (1.1, -1.4, 0.8)
        client.camera.look_at = (0.0, 0.0, 0.14)

    class CheckpointViewer(base_viewer):
        def setup(self):
            server.scene.reset()
            server.scene.set_up_direction("+z")
            loading.remove()
            super().setup()
            self._scene.update(self.env.unwrapped.sim.data)

    def local_viewer(env, policy, checkpoint_manager=None):
        return CheckpointViewer(
            env, policy, frame_rate=20, viser_server=server, checkpoint_manager=checkpoint_manager,
        )

    play.ViserPlayViewer = local_viewer
    play.run_play(
        args.task,
        play.PlayConfig(checkpoint_file=str(checkpoint), num_envs=1, device="cpu", viewer="viser"),
    )


if __name__ == "__main__":
    main()
