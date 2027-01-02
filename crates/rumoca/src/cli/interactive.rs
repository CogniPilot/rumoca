use super::{
    ModelInputArgs, compile_dae_with_inferred_model, compiler_for_source,
    ensure_model_file_readable, simulation_failure_error, simulation_input,
};
use anyhow::{Context, Result};
use rumoca_sim::SimulationSession;
use std::path::{Path, PathBuf};

#[derive(clap::Args, Debug)]
pub struct PrepareArgs {
    #[command(flatten)]
    input: ModelInputArgs,
    /// Output image for the interactive RK profile with default inputs and starts.
    #[arg(long, short, value_name = "IMAGE")]
    output: PathBuf,
    /// Prepare another class from the same sources with independent initialization.
    #[arg(long, value_name = "MODEL=IMAGE", value_parser = parse_target)]
    also: Vec<(String, PathBuf)>,
}

fn parse_target(arg: &str) -> Result<(String, PathBuf), String> {
    let (model, file) = arg
        .split_once('=')
        .filter(|(model, file)| !model.is_empty() && !file.is_empty())
        .ok_or("expected MODEL=IMAGE")?;
    Ok((model.to_owned(), PathBuf::from(file)))
}

pub(super) fn prepare(args: PrepareArgs) -> Result<()> {
    let files = if args.also.is_empty() {
        let (model, _) = compile_dae_with_inferred_model(&args.input, false)?;
        vec![image(model, args.output)?]
    } else {
        #[cfg(not(target_arch = "wasm32"))]
        {
            // Share relocatable function bodies across targets, never solver state.
            let bytes = std::num::NonZeroUsize::new(128 << 20).unwrap();
            rumoca_sim::native_compilation::reuse_within_build(bytes, || batch(args))?
        }
        #[cfg(target_arch = "wasm32")]
        batch(args)?
    };
    for (file, path) in files {
        file.persist_noclobber(&path)
            .with_context(|| path.display().to_string())?;
    }
    Ok(())
}

type Pending = (tempfile::NamedTempFile, PathBuf);

fn batch(args: PrepareArgs) -> Result<Vec<Pending>> {
    let input = &args.input;
    ensure_model_file_readable(&input.model_file)?;
    let source = std::fs::read_to_string(&input.model_file)?;
    let (compiler, first) = compiler_for_source(&source, &input.model_file, &input.options, false)?;
    let mut session = compiler.dae_batch(&source, &input.model_file)?;
    let targets = std::iter::once((first, args.output)).chain(args.also);
    let mut outputs = std::collections::BTreeSet::new();
    let mut files = Vec::new();
    for (name, path) in targets {
        anyhow::ensure!(
            outputs.insert(path.clone()) && !path.try_exists()?,
            "Duplicate output {}",
            path.display()
        );
        files.push(image(session.compile(&name)?, path).with_context(|| name)?);
    }
    Ok(files)
}

fn image(model: rumoca_compile::compile::DaeCompilationResult, path: PathBuf) -> Result<Pending> {
    let model = simulation_input(model);
    let bytes =
        SimulationSession::prepare_interactive_image(&model.dae, model.rumoca_solver_fixed_step)
            .map_err(|error| simulation_failure_error(error, Some(model.dae.source_map())))?;
    let dir = super::parent_dir_or_current(&path);
    std::fs::create_dir_all(dir)?;
    let mut file = tempfile::NamedTempFile::new_in(dir)?;
    std::io::Write::write_all(&mut file, &bytes)?;
    Ok((file, path))
}

pub(super) fn open(image: &Path) -> Result<()> {
    let bytes = std::fs::read(image).with_context(|| image.display().to_string())?;
    let session = SimulationSession::from_image(&bytes)
        .map_err(|error| simulation_failure_error(error, None))?;
    serve(session)
}

pub(super) fn serve(mut session: SimulationSession) -> Result<()> {
    let exit = rumoca_sim::serve_session(
        &mut session,
        std::io::stdin().lock(),
        &mut std::io::stdout().lock(),
    )?;
    match exit {
        rumoca_sim::SessionServeExit::Closed => Ok(()),
        ended => {
            eprintln!("rumoca sim --serve-stdio: session ended without close ({ended:?})");
            std::process::exit(ended.exit_code())
        }
    }
}
