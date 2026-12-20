// SPDX-License-Identifier: Apache-2.0
//! Serialize a continuous PPO actor as a standard ONNX inference graph.

use prost::Message;

const FLOAT: i32 = 1;
const IR_VERSION: i64 = 8;
const OPSET_VERSION: i64 = 13;

// The subset of ONNX ModelProto used by this exporter. Field numbers match
// https://github.com/onnx/onnx/blob/v1.16.2/onnx/onnx.proto3.
#[derive(Message)]
struct Model {
    #[prost(int64, tag = "1")]
    ir_version: i64,
    #[prost(string, tag = "2")]
    producer_name: String,
    #[prost(message, optional, tag = "7")]
    graph: Option<Graph>,
    #[prost(message, repeated, tag = "8")]
    opset_import: Vec<OperatorSet>,
}

#[derive(Message)]
struct OperatorSet {
    #[prost(int64, tag = "2")]
    version: i64,
}

#[derive(Message)]
struct Graph {
    #[prost(message, repeated, tag = "1")]
    node: Vec<Node>,
    #[prost(string, tag = "2")]
    name: String,
    #[prost(message, repeated, tag = "5")]
    initializer: Vec<Tensor>,
    #[prost(message, repeated, tag = "11")]
    input: Vec<ValueInfo>,
    #[prost(message, repeated, tag = "12")]
    output: Vec<ValueInfo>,
}

#[derive(Message)]
struct Node {
    #[prost(string, repeated, tag = "1")]
    input: Vec<String>,
    #[prost(string, repeated, tag = "2")]
    output: Vec<String>,
    #[prost(string, tag = "4")]
    op_type: String,
}

#[derive(Message)]
struct Tensor {
    #[prost(int64, repeated, tag = "1")]
    dims: Vec<i64>,
    #[prost(int32, tag = "2")]
    data_type: i32,
    #[prost(string, tag = "8")]
    name: String,
    #[prost(bytes = "vec", tag = "9")]
    raw_data: Vec<u8>,
}

#[derive(Message)]
struct ValueInfo {
    #[prost(string, tag = "1")]
    name: String,
    #[prost(message, optional, tag = "2")]
    value_type: Option<ValueType>,
}

#[derive(Message)]
struct ValueType {
    #[prost(message, optional, tag = "1")]
    tensor_type: Option<TensorType>,
}

#[derive(Message)]
struct TensorType {
    #[prost(int32, tag = "1")]
    elem_type: i32,
    #[prost(message, optional, tag = "2")]
    shape: Option<Shape>,
}

#[derive(Message)]
struct Shape {
    #[prost(message, repeated, tag = "1")]
    dim: Vec<Dimension>,
}

#[derive(Message)]
struct Dimension {
    #[prost(oneof = "DimensionValue", tags = "1, 2")]
    value: Option<DimensionValue>,
}

#[derive(prost::Oneof)]
enum DimensionValue {
    #[prost(int64, tag = "1")]
    Fixed(i64),
    #[prost(string, tag = "2")]
    Symbolic(String),
}

fn tensor(name: &str, dims: &[usize], values: impl Iterator<Item = f32>) -> Tensor {
    Tensor {
        dims: dims.iter().map(|&size| size as i64).collect(),
        data_type: FLOAT,
        name: name.to_owned(),
        raw_data: values.flat_map(f32::to_le_bytes).collect(),
    }
}

fn value_info(name: &str, width: usize) -> ValueInfo {
    ValueInfo {
        name: name.to_owned(),
        value_type: Some(ValueType {
            tensor_type: Some(TensorType {
                elem_type: FLOAT,
                shape: Some(Shape {
                    dim: vec![
                        Dimension {
                            value: Some(DimensionValue::Symbolic("batch".into())),
                        },
                        Dimension {
                            value: Some(DimensionValue::Fixed(width as i64)),
                        },
                    ],
                }),
            }),
        }),
    }
}

fn affine_initializers(weights: &[f64], input: usize, output: usize, stem: &str) -> [Tensor; 2] {
    // Each Modelica row holds one neuron's weights followed by its bias.
    // ONNX MatMul takes one row per input feature.
    let row_width = input + 1;
    let matrix =
        (0..input).flat_map(|j| (0..output).map(move |i| weights[i * row_width + j] as f32));
    let bias = (0..output).map(|i| weights[i * row_width + input] as f32);
    [
        tensor(&format!("{stem}_weights"), &[input, output], matrix),
        tensor(&format!("{stem}_bias"), &[output], bias),
    ]
}

/// Number of coefficients in the shared layer and both network heads.
pub fn parameter_count(observations: usize, actions: usize, hidden: usize) -> Option<usize> {
    let first = hidden.checked_mul(observations.checked_add(1)?)?;
    let heads = actions
        .checked_add(1)?
        .checked_mul(hidden.checked_add(1)?)?;
    first.checked_add(heads)
}

/// Export the deterministic actor from a Rumoca PPO actor-and-critic weight vector.
/// The observation and action tensors both have a dynamic batch dimension.
pub fn encode_actor(
    observations: usize,
    actions: usize,
    hidden: usize,
    scale: f32,
    weights: &[f64],
) -> std::io::Result<Vec<u8>> {
    let size = parameter_count(observations, actions, hidden);
    if observations == 0
        || actions == 0
        || hidden == 0
        || size != Some(weights.len())
        || !scale.is_finite()
        || scale <= 0.0
        || weights.iter().any(|&weight| !(weight as f32).is_finite())
    {
        return Err(std::io::Error::new(
            std::io::ErrorKind::InvalidData,
            "Invalid PPO actor dimensions or weights",
        ));
    }
    let actor_start = hidden * (observations + 1);
    let mut initializer = Vec::from(affine_initializers(weights, observations, hidden, "hidden"));
    initializer.extend(affine_initializers(
        &weights[actor_start..],
        hidden,
        actions,
        "actor",
    ));
    initializer.push(tensor("action_scale", &[], std::iter::once(scale)));
    let node = [
        (
            "MatMul",
            &["observation", "hidden_weights"][..],
            "hidden_product",
        ),
        (
            "Add",
            &["hidden_product", "hidden_bias"][..],
            "hidden_affine",
        ),
        ("Tanh", &["hidden_affine"][..], "hidden"),
        ("MatMul", &["hidden", "actor_weights"][..], "actor_product"),
        ("Add", &["actor_product", "actor_bias"][..], "actor_affine"),
        ("Tanh", &["actor_affine"][..], "mean"),
        ("Mul", &["mean", "action_scale"][..], "action"),
    ]
    .into_iter()
    .map(|(op, inputs, output)| Node {
        op_type: op.to_owned(),
        input: inputs.iter().map(|&name| name.to_owned()).collect(),
        output: vec![output.to_owned()],
    })
    .collect();
    let graph = Graph {
        name: "Rumoca PPO actor".into(),
        initializer,
        node,
        input: vec![value_info("observation", observations)],
        output: vec![value_info("action", actions)],
    };
    Ok(Model {
        ir_version: IR_VERSION,
        producer_name: "Rumoca".into(),
        graph: Some(graph),
        opset_import: vec![OperatorSet {
            version: OPSET_VERSION,
        }],
    }
    .encode_to_vec())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn values(graph: &Graph, name: &str) -> Vec<f32> {
        let tensor = graph
            .initializer
            .iter()
            .find(|tensor| tensor.name == name)
            .unwrap();
        tensor
            .raw_data
            .chunks_exact(4)
            .map(|chunk| f32::from_le_bytes(chunk.try_into().unwrap()))
            .collect()
    }

    #[test]
    fn actor_exports_transposed_weights_and_its_own_bias() {
        let weights: Vec<_> = (1..=12).map(f64::from).collect();
        let artifact = encode_actor(2, 1, 2, 0.8, &weights).unwrap();
        let graph = Model::decode(artifact.as_slice()).unwrap().graph.unwrap();
        assert_eq!(values(&graph, "hidden_weights"), [1.0, 4.0, 2.0, 5.0]);
        assert_eq!(values(&graph, "hidden_bias"), [3.0, 6.0]);
        assert_eq!(values(&graph, "actor_weights"), [7.0, 8.0]);
        assert_eq!(values(&graph, "actor_bias"), [9.0]);
        assert_eq!(graph.input[0].name, "observation");
        assert_eq!(graph.output[0].name, "action");
    }

    #[test]
    fn inconsistent_checkpoints_fail_before_encoding() {
        assert!(encode_actor(2, 1, 2, 0.8, &[0.0; 11]).is_err());
        assert!(encode_actor(2, 1, 2, 0.8, &[f64::INFINITY; 12]).is_err());
        assert!(encode_actor(usize::MAX, 1, 2, 0.8, &[0.0; 12]).is_err());
    }
}
