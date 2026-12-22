//! Native FMI 3 co-simulation host for the Modelica Render pose interface.

use crate::{EntityPose, Result};
use fmi_sys::fmi3::{
    Fmi3Binding, fmi3Instance, fmi3Status, fmi3Status_fmi3OK as FMI_OK,
    fmi3Status_fmi3Warning as FMI_WARNING,
};
use roxmltree::{Document, Node};
use std::{
    collections::BTreeMap,
    env::consts::{ARCH, DLL_SUFFIX, OS},
    ffi::CString,
    fs::{self, File},
    io,
    path::Path,
    ptr::{null, null_mut},
};

pub struct Simulation {
    model: NativeModel,
    pose_refs: [u32; 3],
    inputs: BTreeMap<String, u32>,
    outputs: Vec<f64>,
    poses: Vec<EntityPose>,
    entities: usize,
    time: f64,
}

struct NativeModel {
    instance: fmi3Instance,
    binding: Fmi3Binding,
    _archive: tempfile::TempDir,
}

impl Drop for NativeModel {
    fn drop(&mut self) {
        // SAFETY: The instance belongs to this library and has not been freed.
        unsafe { self.binding.fmi3FreeInstance(self.instance) };
    }
}

fn status(status: fmi3Status, operation: &str) -> Result<()> {
    match status {
        FMI_OK | FMI_WARNING => Ok(()),
        _ => Err(io::Error::other(format!("{operation} returned FMI status {status}")).into()),
    }
}

fn attribute<'a>(node: Node<'a, '_>, name: &str) -> Result<&'a str> {
    node.attribute(name).ok_or_else(|| {
        io::Error::other(format!("Missing {name} on {}", node.tag_name().name())).into()
    })
}

fn value_ref(variable: Node<'_, '_>) -> Result<u32> {
    Ok(attribute(variable, "valueReference")?.parse()?)
}

fn dimensions(model: &NativeModel, variable: Node<'_, '_>) -> Result<Vec<usize>> {
    variable
        .children()
        .filter(|node| node.has_tag_name("Dimension"))
        .map(|dimension| {
            let size = if let Some(start) = dimension.attribute("start") {
                start.parse()?
            } else {
                let reference = value_ref(dimension)?;
                let mut length: u64 = 0;
                // SAFETY: The FMI dimension has one UInt64 reference and one output slot.
                let result = unsafe {
                    model
                        .binding
                        .fmi3GetUInt64(model.instance, &reference, 1, &mut length, 1)
                };
                status(result, "fmi3GetUInt64")?;
                length
            };
            Ok(usize::try_from(size)?)
        })
        .collect()
}

impl NativeModel {
    fn open(archive: tempfile::TempDir, root: Node<'_, '_>) -> Result<Self> {
        let cs = root
            .children()
            .find(|node| node.has_tag_name("CoSimulation"))
            .ok_or_else(|| io::Error::other("The FMU has no CoSimulation interface"))?;
        let id = attribute(cs, "modelIdentifier")?;
        if id.is_empty()
            || !id
                .bytes()
                .all(|byte| byte.is_ascii_alphanumeric() || byte == b'_')
        {
            return Err(io::Error::other("Invalid FMI model identifier").into());
        }
        let os = if OS == "macos" { "darwin" } else { OS };
        let library = archive
            .path()
            .join("binaries")
            .join(format!("{ARCH}-{os}"))
            .join(format!("{id}{DLL_SUFFIX}"));
        let token = CString::new(attribute(root, "instantiationToken")?)?;
        let resources = archive.path().join("resources").join("");
        let resources_path = CString::new(resources.as_os_str().as_encoded_bytes())?;
        let resources = if resources.is_dir() {
            resources_path.as_ptr()
        } else {
            null()
        };
        // SAFETY: The caller selects the native FMU to load. The bindings use its FMI 3 ABI.
        let binding = unsafe { Fmi3Binding::new(library) }?;
        if binding.fmi3InstantiateCoSimulation.is_err()
            || binding.fmi3FreeInstance.is_err()
            || binding.fmi3EnterInitializationMode.is_err()
            || binding.fmi3ExitInitializationMode.is_err()
            || binding.fmi3GetUInt64.is_err()
            || binding.fmi3GetFloat64.is_err()
            || binding.fmi3SetFloat64.is_err()
            || binding.fmi3DoStep.is_err()
        {
            return Err(io::Error::other("FMU is missing required FMI 3 functions").into());
        }
        // SAFETY: Strings and any requested arrays remain valid throughout the call.
        let instance = unsafe {
            binding.fmi3InstantiateCoSimulation(
                c"bevy_world".as_ptr(),
                token.as_ptr(),
                resources,
                false,
                false,
                false,
                false,
                null(),
                0,
                null_mut(),
                None,
                None,
            )
        };
        if instance.is_null() {
            return Err(io::Error::other("FMU instantiation failed").into());
        }
        let model = Self {
            instance,
            binding,
            _archive: archive,
        };
        // SAFETY: The model owns a live instance in instantiated mode.
        unsafe {
            status(
                model
                    .binding
                    .fmi3EnterInitializationMode(instance, false, 0.0, 0.0, false, 0.0),
                "fmi3EnterInitializationMode",
            )?;
            status(
                model.binding.fmi3ExitInitializationMode(instance),
                "fmi3ExitInitializationMode",
            )?;
        }
        Ok(model)
    }
}

type Variables<'a, 'xml> = BTreeMap<&'a str, Node<'a, 'xml>>;

fn render_layout(model: &NativeModel, variables: &Variables<'_, '_>) -> Result<([u32; 3], usize)> {
    let mut selected = None;
    for (&name, &pose) in variables {
        let Some(prefix) = name.strip_suffix(".pose") else {
            continue;
        };
        let Some((&id, &mesh)) = variables
            .get(format!("{prefix}.id").as_str())
            .zip(variables.get(format!("{prefix}.meshId").as_str()))
        else {
            continue;
        };
        let [count, 7] = dimensions(model, pose)?[..] else {
            continue;
        };
        if dimensions(model, id)? != [count] || dimensions(model, mesh)? != [count] {
            continue;
        }
        let layout = ([value_ref(id)?, value_ref(mesh)?, value_ref(pose)?], count);
        if prefix == "render" {
            return Ok(layout);
        }
        selected = Some(match selected {
            Some(_) => Err(io::Error::other(
                "Multiple ECS Render tables. Expose one as render.",
            )),
            None => Ok(layout),
        });
    }
    Ok(selected
        .ok_or_else(|| io::Error::other("No ECS Render table with id, meshId and [n,7] pose"))??)
}

fn index(value: f64) -> Result<u32> {
    if value.is_finite() && value.fract() == 0.0 && (0.0..=f64::from(u32::MAX)).contains(&value) {
        Ok(value as u32)
    } else {
        Err(io::Error::other(format!("Invalid ECS identifier {value}")).into())
    }
}

impl Simulation {
    pub fn open(path: &Path) -> Result<Self> {
        let archive = tempfile::tempdir()?;
        zip::ZipArchive::new(File::open(path)?)?.extract(archive.path())?;
        let xml = fs::read_to_string(archive.path().join("modelDescription.xml"))?;
        let document = Document::parse(&xml)?;
        let root = document.root_element();
        if !root.has_tag_name("fmiModelDescription") || attribute(root, "fmiVersion")? != "3.0" {
            return Err(io::Error::other("Expected an FMI 3 model description").into());
        }
        let variables: Variables<'_, '_> = root
            .children()
            .find(|node| node.has_tag_name("ModelVariables"))
            .ok_or_else(|| io::Error::other("FMU specifies no model variables"))?
            .children()
            .filter(|node| node.has_tag_name("Float64"))
            .map(|node| Ok((attribute(node, "name")?, node)))
            .collect::<Result<_>>()?;
        let model = NativeModel::open(archive, root)?;
        let (pose_refs, entities) = render_layout(&model, &variables)?;
        let inputs = variables
            .into_iter()
            .filter(|(_, node)| {
                node.attribute("causality") == Some("input")
                    && !node.children().any(|child| child.has_tag_name("Dimension"))
            })
            .map(|(name, node)| Ok((name.to_owned(), value_ref(node)?)))
            .collect::<Result<_>>()?;
        let values = entities
            .checked_mul(9)
            .ok_or_else(|| io::Error::other("Render layout overflow"))?;
        Ok(Self {
            model,
            pose_refs,
            inputs,
            outputs: vec![0.0; values],
            poses: Vec::with_capacity(entities),
            entities,
            time: 0.0,
        })
    }

    pub fn time(&self) -> f64 {
        self.time
    }

    pub fn set_real_input(&mut self, name: &str, value: f64) -> Result<()> {
        let reference = self
            .inputs
            .get(name)
            .ok_or_else(|| io::Error::other(format!("No scalar Real input {name}")))?;
        if !value.is_finite() {
            return Err(io::Error::other("Nonfinite command").into());
        }
        // SAFETY: The FMI schema identifies this input as one scalar Float64 value.
        let result = unsafe {
            self.model
                .binding
                .fmi3SetFloat64(self.model.instance, reference, 1, &value, 1)
        };
        status(result, "fmi3SetFloat64")
    }

    pub fn step(&mut self, step: f64) -> Result<()> {
        let expected = self.time + step;
        if !expected.is_finite() || expected <= self.time {
            return Err(io::Error::other("Communication step must advance time").into());
        }
        let (mut event, mut terminate, mut early, mut last) = (false, false, false, self.time);
        // SAFETY: All FMI output pointers point to live, distinct locations for this call.
        let result = unsafe {
            self.model.binding.fmi3DoStep(
                self.model.instance,
                self.time,
                step,
                true,
                &mut event,
                &mut terminate,
                &mut early,
                &mut last,
            )
        };
        status(result, "fmi3DoStep")?;
        if event
            || terminate
            || early
            || !last.is_finite()
            || (last - expected).abs() > 8.0 * f64::EPSILON * expected.abs().max(1.0)
        {
            return Err(
                io::Error::other("FMU did not finish the requested communication step").into(),
            );
        }
        self.time = last;
        Ok(())
    }

    pub fn poses(&mut self) -> Result<&[EntityPose]> {
        // SAFETY: The checked dimensions allocate one value buffer for all three references.
        let result = unsafe {
            self.model.binding.fmi3GetFloat64(
                self.model.instance,
                self.pose_refs.as_ptr(),
                self.pose_refs.len(),
                self.outputs.as_mut_ptr(),
                self.outputs.len(),
            )
        };
        status(result, "fmi3GetFloat64")?;
        let (ids, rest) = self.outputs.split_at(self.entities);
        let (meshes, positions) = rest.split_at(self.entities);
        self.poses.clear();
        for ((id, mesh), row) in ids.iter().zip(meshes).zip(positions.chunks_exact(7)) {
            self.poses.push(EntityPose {
                id: index(*id)?,
                mesh: index(*mesh)?,
                position: row[..3].try_into()?,
                quaternion: row[3..].try_into()?,
            });
        }
        Ok(&self.poses)
    }
}
