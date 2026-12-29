#[cfg(target_arch = "wasm32")]
fn main() {}

#[cfg(all(not(target_arch = "wasm32"), feature = "window"))]
fn main() -> Result<(), Box<dyn std::error::Error>> {
    rumoca_lab::app::run()
}

#[cfg(all(not(target_arch = "wasm32"), not(feature = "window")))]
fn main() -> Result<(), Box<dyn std::error::Error>> {
    use clap::Parser;
    #[derive(Parser)]
    struct Cli {
        #[command(subcommand)]
        command: rumoca_lab::hardware::Command,
    }
    Cli::parse().command.run()
}
