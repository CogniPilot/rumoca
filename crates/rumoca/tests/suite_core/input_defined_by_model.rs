//! An input of the simulated model gets its value from outside the model, so
//! an assignment of the model that defines it makes the model invalid. It is
//! refused with that reason (ED025), not as an unsupported construct (#1018).
//! The same part placed in a model that binds the input is valid.

use rumoca::Compiler;

const SOURCE: &str = r#"package P
  model Direct
    discrete input Real x[2];
    Real y = sum(x);
  equation
    when sample(0, 0.1) then
      x = {time, 2*time};
    end when;
  end Direct;
  model Base
    replaceable input Real x[2];
    Real y = sum(x);
  end Base;
  model Redeclared
    // The redeclaration omits `input`, but keeps the original declaration's.
    extends Base(redeclare discrete Real x[2]);
  equation
    when sample(0, 0.1) then
      x = {time, 2*time};
    end when;
  end Redeclared;
  model Contained
    Base part(x = {1, 2});
  end Contained;
end P;
"#;

fn compile(model: &str) -> Result<rumoca::CompilationResult, String> {
    Compiler::new()
        .model(&format!("P.{model}"))
        .compile_str(SOURCE, "P.mo")
        .map_err(|error| format!("{error:?}"))
}

#[test]
fn an_assignment_to_an_input_of_the_simulated_model_names_the_rule() {
    for model in ["Direct", "Redeclared"] {
        let error = compile(model).expect_err("an assigned input is refused");
        assert!(
            error.contains("ED025")
                && error
                    .contains("`x` is an input of the simulated model, but the model defines it"),
            "{model}: refused for defining an input: {error}"
        );
        assert!(
            !error.contains("not a discrete coordinate"),
            "{model}: not the generic when-assignment refusal: {error}"
        );
    }
}

#[test]
fn the_input_bound_where_the_part_is_used_is_valid() {
    compile("Contained").unwrap_or_else(|error| panic!("Contained compiles: {error}"));
}
