use super::*;
use std::time::Duration;

#[test]
fn chart_files_are_reserved_in_both_packs() {
    for (world, file) in [
        ("RumPakCities.Worlds.Indianapolis.World", "chart.jpg"),
        ("RumPakStd.Worlds.Ocean.World", "chart.png"),
    ] {
        assert!(crate::meshes::generated(&path(world, file).unwrap()));
    }
    let airport = "RumPakStd.Worlds.PurdueAirport.World";
    for file in [
        "lafayette.jpg",
        "midwest.png",
        "../chart.png",
        "preview.png",
    ] {
        assert!(path(airport, file).is_err());
    }
    assert!(path("RumPakStd.Worlds.other/dir.World", "chart.jpg").is_err());
}

#[test]
fn private_mesh_overrides_stale_export_and_cache_tracks_textures() -> Result<()> {
    let temp = tempfile::tempdir()?;
    let root = temp.path();
    let dest = root.join("private");
    let relative = path("RumPakStd.Worlds.PurdueAirport.World", "chart.jpg")?;
    let output = dest.join(&relative);
    let source = root.join(&relative);
    let folder = source.parent().unwrap();
    fs::create_dir_all(folder)?;
    fs::create_dir_all(output.parent().unwrap())?;
    let texture = folder.join("day.webp");
    for name in [
        "PurdueAirport.glb",
        "edge-far.glb",
        "region-near.glb.gz",
        "day.webp",
    ] {
        fs::write(folder.join(name), "stale")?;
    }
    let inputs = Inputs::collect(root, &dest, &relative)?;
    let mesh = output.with_file_name("PurdueAirport.glb");
    assert_eq!(inputs.meshes, std::slice::from_ref(&mesh));
    for file in &inputs.dependencies {
        if !file.exists() {
            fs::create_dir_all(file.parent().unwrap())?;
            fs::write(file, "source")?;
        }
    }
    let written = SystemTime::now() + Duration::from_secs(30);
    fs::write(&output, [1u8; 32])?;
    fs::File::options()
        .write(true)
        .open(&output)?
        .set_modified(written)?;
    assert!(!inputs.fresh(&output));
    fs::write(mesh, "fresh")?;
    assert!(inputs.fresh(&output));
    fs::File::options()
        .write(true)
        .open(texture)?
        .set_modified(written + Duration::from_secs(1))?;
    assert!(!inputs.fresh(&output));
    Ok(())
}

#[test]
fn modelica_layers_render_the_new_basin_mesh() -> Result<()> {
    let root = crate::workspace();
    let model = gui::chart_layers(&root)?;
    let layers = layers(&model)?;
    assert!(
        layers
            .iter()
            .any(|l| l.relative.contains("/Ocean/") && l.bathymetry)
    );
    let basin = layers
        .iter()
        .find(|l| l.relative.contains("/IihrWaveBasin/"))
        .unwrap();
    assert_eq!(
        [basin.west, basin.south, basin.east, basin.north],
        [-8., -14., 40., 14.]
    );
    let dir = tempfile::tempdir()?;
    crate::catalog::save(&dir.path().join(super::super::PACK))?;
    bake(&root, dir.path(), basin)?;
    let output = dir.path().join(&basin.relative);
    assert_eq!(image::image_dimensions(&output)?, (1024, 597));
    let inputs = Inputs::collect(&root, dir.path(), &basin.relative)?;
    assert!(inputs.fresh(&output));
    let stamp = fs::metadata(&output)?.modified()?;
    bake(&root, dir.path(), basin)?;
    assert_eq!(fs::metadata(output)?.modified()?, stamp);
    Ok(())
}

#[test]
fn webp_only_materials_validate_their_image_index() {
    let scene = |index: u32| {
        serde_json::from_value(serde_json::json!({
            "asset": {"version": "2.0"},
            "extensionsRequired": ["EXT_texture_webp"],
            "images": [{"uri": "tile.webp"}],
            "textures": [{"extensions": {"EXT_texture_webp": {"source": index}}}]
        }))
        .unwrap()
    };
    let valid = raster::validated(scene(0)).unwrap();
    assert_eq!(valid.textures().next().unwrap().source().index(), 0);
    assert!(raster::validated(scene(1)).is_err());
}
