//! SPEC_0021: the same model compiles to the same DAE every time in one
//! process. An algorithm `if` joins each assigned target into one
//! conditional; those were issued in hash-set order, which differs between
//! compiles, so the expression arena was renumbered (CartPoleSwingUp).

const SOURCE: &str = r#"
model Joined
  Real x(start = 0, fixed = true);
  discrete Real a(start = 0, fixed = true), b(start = 0, fixed = true),
    c(start = 0, fixed = true), d(start = 0, fixed = true),
    e(start = 0, fixed = true), f(start = 0, fixed = true),
    g(start = 0, fixed = true), h(start = 0, fixed = true);
equation
  der(x) = 1;
algorithm
  when sample(0, 0.1) then
    if x > 0.5 then
      a := 1; b := 2; c := 3; d := 4; e := 5; f := 6; g := 7; h := 8;
    else
      a := -1; b := -2; c := -3; d := -4; e := -5; f := -6; g := -7; h := -8;
    end if;
  end when;
end Joined;
"#;

#[test]
fn an_algorithm_if_joins_its_targets_in_the_same_order_every_compile() {
    let daes: Vec<String> = (0..4)
        .map(|_| {
            let mut session = rumoca_compile::Session::default();
            session.add_document("Joined.mo", SOURCE).unwrap();
            let compiled = session.compile_model("Joined").unwrap();
            serde_json::to_string(&compiled.dae).unwrap()
        })
        .collect();
    assert!(
        daes.windows(2).all(|pair| pair[0] == pair[1]),
        "the same model compiled to different DAEs in one process"
    );
}
