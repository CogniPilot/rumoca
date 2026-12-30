//! Native FMI 3 co-simulation host for the Modelica Render pose interface.

use crate::Result;
use rumoca_adapter_bevy::EntityPose;
use fmi::{
    fmi3::{CoSimulation, Common, Fmi3Model, GetSet, import::Fmi3Import, instance::InstanceCS},
    traits::FmiImport,
};
use roxmltree::{Document, Node};
use std::{
    collections::BTreeMap,
    fs::{self, File},
    io,
    path::Path,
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
    instance: InstanceCS,
    _archive: Fmi3Import,
}

fn attribute<'a>(node: Node<'a, '_>, name: &str) -> Result<&'a str> {
    node.attribute(name).ok_or_else(|| {
        io::Error::other(format!("Missing {name} on {}", node.tag_name().name())).into()
    })
}

fn value_ref(variable: Node<'_, '_>) -> Result<u32> {
    Ok(attribute(variable, "valueReference")?.parse()?)
}

fn dimensions(model: &mut NativeModel, variable: Node<'_, '_>) -> Result<Vec<usize>> {
    variable
        .children()
        .filter(|node| node.has_tag_name("Dimension"))
        .map(|dimension| {
            let size = if let Some(start) = dimension.attribute("start") {
                start.parse()?
            } else {
                let reference = value_ref(dimension)?;
                let mut length: u64 = 0;
                model
                    .instance
                    .get_uint64(&[reference], std::slice::from_mut(&mut length))?;
                length
            };
            Ok(usize::try_from(size)?)
        })
        .collect()
}

// fmi-schema 0.8 rejects the optional FMI 3 unit attribute on real variables.
// Keep the original document for signal metadata and adapt only the binding input.
fn binding_xml(xml: &str, root: Node<'_, '_>) -> Result<String> {
    let mut result = String::with_capacity(xml.len());
    let mut offset = 0;
    for variable in root
        .children()
        .filter(|node| node.has_tag_name("ModelVariables"))
        .flat_map(|node| node.children())
        .filter(|node| node.has_tag_name("Float64") || node.has_tag_name("Float32"))
    {
        let Some(unit) = variable.attribute_node("unit") else {
            continue;
        };
        if variable.attribute("causality") == Some("independent") && unit.value() != "s" {
            return Err(io::Error::other("FMI communication times must be in seconds").into());
        }
        result.push_str(&xml[offset..unit.range().start]);
        offset = unit.range().end;
    }
    result.push_str(&xml[offset..]);
    Ok(result)
}

impl NativeModel {
    fn open(archive: tempfile::TempDir, xml: &str, root: Node<'_, '_>) -> Result<Self> {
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
        let import = Fmi3Import::new(archive, &binding_xml(xml, root)?)?;
        let binding = import.binding(id)?;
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
        let mut instance = import.instantiate_cs("bevy_world", false, false, false, false, &[])?;
        instance.enter_initialization_mode(None, 0., None)?;
        instance.exit_initialization_mode()?;
        Ok(Self {
            instance,
            _archive: import,
        })
    }
}

type Variables<'a, 'xml> = BTreeMap<&'a str, Node<'a, 'xml>>;

fn render_layout(
    model: &mut NativeModel,
    variables: &Variables<'_, '_>,
) -> Result<([u32; 3], usize)> {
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
        let mut model = NativeModel::open(archive, &xml, root)?;
        let (pose_refs, entities) = render_layout(&mut model, &variables)?;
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
        self.model.instance.set_float64(&[*reference], &[value])?;
        Ok(())
    }

    pub fn step(&mut self, step: f64) -> Result<()> {
        let expected = self.time + step;
        if !expected.is_finite() || expected <= self.time {
            return Err(io::Error::other("Communication step must advance time").into());
        }
        let (mut event, mut terminate, mut early, mut last) = (false, false, false, self.time);
        self.model.instance.do_step(
            self.time,
            step,
            true,
            &mut event,
            &mut terminate,
            &mut early,
            &mut last,
        )?;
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
        self.model
            .instance
            .get_float64(&self.pose_refs, &mut self.outputs)?;
        let (ids, rest) = self.outputs.split_at(self.entities);
        let (meshes, positions) = rest.split_at(self.entities);
        self.poses.clear();
        for ((id, mesh), row) in ids.iter().zip(meshes).zip(positions.chunks_exact(7)) {
            self.poses.push(EntityPose::from_enu_row(*id, *mesh, row)?);
        }
        Ok(&self.poses)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn imports_unit_bearing_time_without_rewriting_the_signal_table() -> Result<()> {
        let xml = r#"<fmiModelDescription fmiVersion="3.0" modelName="World" instantiationToken="t">
            <CoSimulation modelIdentifier="World"/>
            <UnitDefinitions><Unit name="s"><BaseUnit s="1"/></Unit></UnitDefinitions>
            <ModelVariables>
                <Float64 name="time" valueReference="0" causality="independent" unit="s"/>
                <Float64 unit="m" name="x" valueReference="1" causality="input" start="0"/>
            </ModelVariables>
            <ModelStructure/>
        </fmiModelDescription>"#;
        let document = Document::parse(xml)?;
        let source = binding_xml(xml, document.root_element())?;
        Fmi3Import::new(tempfile::tempdir()?, &source)?;
        assert!(source.contains(r#"<Unit name="s">"#));
        assert_eq!(
            document
                .descendants()
                .filter(|node| node.has_attribute("unit"))
                .count(),
            2
        );
        let invalid = xml.replace(r#"unit="s""#, r#"unit="ms""#);
        assert!(binding_xml(&invalid, Document::parse(&invalid)?.root_element()).is_err());
        Ok(())
    }
}
