fn main() {
    rumoca_lab_codegen::build(rumoca_lab_codegen::Host::Bevy);
    if std::env::var_os("CARGO_FEATURE_DESKTOP").is_some() {
        rumoca_lab_codegen::meshes::build_desktop();
    }
}
