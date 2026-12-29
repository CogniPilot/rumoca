use super::{BinaryOp, CompareOp, UnaryOp};

pub fn eval_unary(op: UnaryOp, value: f64) -> f64 {
    match op {
        UnaryOp::Neg => -value,
        UnaryOp::Not => (value == 0.0) as u8 as f64,
        UnaryOp::Abs => value.abs(),
        UnaryOp::Sign => rumoca_core::modelica_sign(value),
        UnaryOp::Sqrt => value.sqrt(),
        UnaryOp::Floor => value.floor(),
        UnaryOp::Ceil => value.ceil(),
        UnaryOp::Trunc => value.trunc(),
        UnaryOp::Sin => rumoca_core::real_math::sin(value),
        UnaryOp::Cos => rumoca_core::real_math::cos(value),
        UnaryOp::Tan => rumoca_core::real_math::tan(value),
        UnaryOp::Asin => rumoca_core::real_math::asin(value),
        UnaryOp::Acos => rumoca_core::real_math::acos(value),
        UnaryOp::Atan => rumoca_core::real_math::atan(value),
        UnaryOp::Sinh => rumoca_core::real_math::sinh(value),
        UnaryOp::Cosh => rumoca_core::real_math::cosh(value),
        UnaryOp::Tanh => rumoca_core::real_math::tanh(value),
        UnaryOp::Exp => rumoca_core::real_math::exp(value),
        UnaryOp::Log => rumoca_core::real_math::log(value),
        UnaryOp::Log10 => rumoca_core::real_math::log10(value),
    }
}

pub fn eval_binary(op: BinaryOp, lhs: f64, rhs: f64) -> f64 {
    match op {
        BinaryOp::Add => lhs + rhs,
        BinaryOp::Sub => lhs - rhs,
        BinaryOp::Mul => lhs * rhs,
        BinaryOp::Div => lhs / rhs,
        BinaryOp::Pow => rumoca_core::real_math::pow(lhs, rhs),
        BinaryOp::And => ((lhs != 0.0) && (rhs != 0.0)) as u8 as f64,
        BinaryOp::Or => ((lhs != 0.0) || (rhs != 0.0)) as u8 as f64,
        BinaryOp::Atan2 => rumoca_core::real_math::atan2(lhs, rhs),
        BinaryOp::Min => rumoca_ir_solve::real_extremum(lhs, rhs, true),
        BinaryOp::Max => rumoca_ir_solve::real_extremum(lhs, rhs, false),
    }
}

pub fn eval_compare(op: CompareOp, lhs: f64, rhs: f64) -> f64 {
    op.compare_as_f64(lhs, rhs)
}
