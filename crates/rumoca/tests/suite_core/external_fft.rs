//! A wrapper with the MSL 4.1 real FFT interface and independent formal names.
use rumoca_compile::Session;
use rumoca_sim::{SimOptions, simulate_dae};

const SOURCE: &str = r##"
package Signal
  pure function spectrum
    input Real samples[:];
    output Integer status;
    output Real magnitude[div(size(samples,1),2)+1];
    output Real angle[div(size(samples,1),2)+1];
  protected
    Real scratch[3*size(samples,1)+2*(div(size(samples,1),2)+1)];
    external "C" status = ModelicaFFT_kiss_fftr(samples, size(samples,1),
        scratch, size(scratch,1), magnitude, angle)
      annotation(IncludeDirectory="modelica://Modelica/Resources/C-Sources",
                 Include="#include \"ModelicaFFT.h\"", Library="ModelicaExternalC");
  end spectrum;
  model M
    Integer info;
    Real a[3], p[3];
  equation
    (info,a,p) = spectrum({0,1+time,0,-1-time});
  end M;
end Signal;
"##;

#[test]
fn compiled_spectrum_uses_modelica_without_exposing_the_numerics_package() {
    let mut session = Session::default();
    session.add_document("Signal.mo", SOURCE).unwrap();
    session
        .add_document(
            "user.mo",
            "package Rumoca package FFT constant Integer amplitudesAndPhases = 42; end FFT; end Rumoca;",
        )
        .unwrap();
    let model = session.compile_model("Signal.M").unwrap();
    assert!(model.flat.functions.values().all(|f| f.external.is_none()));
    assert!(
        session
            .get_document("embedded:/Rumoca/FFT/package.mo")
            .is_none()
    );
    let result = simulate_dae(
        &model.dae,
        &SimOptions {
            t_end: 0.1,
            ..Default::default()
        },
    )
    .unwrap();
    let column = |name: &str| &result.data[result.names.iter().position(|n| n == name).unwrap()];
    assert!(!result.times.is_empty());
    for (row, &t) in result.times.iter().enumerate() {
        assert_eq!(column("info")[row], 0.0);
        assert!((column("a[2]")[row] - 2.0 * (1.0 + t) / 3.0).abs() < 1e-12);
        assert!((column("p[2]")[row] + std::f64::consts::FRAC_PI_2).abs() < 1e-12);
    }
}

/// Six samples exercise the mixed-radix transform. The last write of
/// the sampled buffer must be visible to the call at that same tick.
#[test]
fn a_sampled_impulse_reaches_the_transform_on_its_last_tick() {
    let source = SOURCE.replace(
        "Integer info;
    Real a[3], p[3];
  equation
    (info,a,p) = spectrum({0,1+time,0,-1-time});",
        "Integer info(start=-1, fixed=true);
    Integer tick(start=0, fixed=true);
    Real buf[6](each start=0, each fixed=true);
    Real a[4](each start=0, each fixed=true), p[4](each start=0, each fixed=true);
  algorithm
    when sample(0,0.01) then
      tick := pre(tick)+1;
      if tick <= 6 then
        buf[tick] := if tick == 6 then 4.0 else 0.0;
      end if;
      if tick == 6 then
        (info,a,p) := spectrum(buf);
      end if;
    end when;",
    );
    let mut session = Session::default();
    session.add_document("Signal.mo", &source).unwrap();
    let model = session.compile_model("Signal.M").unwrap();
    let options = SimOptions {
        t_end: 0.08,
        ..Default::default()
    };
    assert_impulse(&simulate_dae(&model.dae, &options).unwrap());
}

#[test]
fn terminal_transform_includes_the_last_trigger_and_holds_results_until_stop() {
    let mut session = Session::default();
    session.add_document("Signal.mo", SOURCE).unwrap();
    session
        .add_document(
            "Analyzer.mo",
            r#"
model Analyzer
  Integer info(start=-1, fixed=true);
  Integer tick(start=0, fixed=true);
  Real buf[6](each start=0, each fixed=true);
  Real a[4](each start=0, each fixed=true), p[4](each start=0, each fixed=true);
  Boolean trigger;
equation
  trigger = sample(0.25, 0.0625);
algorithm
  when {trigger} then
    tick := pre(tick)+1;
    if tick <= 6 then
      buf[tick] := if tick == 6 then 4.0 else 0.0;
    end if;
  end when;
  when terminal() then
    if tick < 6 then
      assert(false, "Need six samples");
    else
      (info,a,p) := Signal.spectrum(buf);
      assert(info == 0, "Transform failed");
    end if;
  end when;
end Analyzer;
"#,
        )
        .unwrap();
    let model = session.compile_model("Analyzer").unwrap();
    let options = SimOptions {
        t_end: 0.5625,
        dt: Some(0.0625),
        ..Default::default()
    };
    let result = simulate_dae(&model.dae, &options).unwrap();
    let info = &result.data[result.names.iter().position(|n| n == "info").unwrap()];
    assert!(info[..info.len() - 1].iter().all(|&status| status == -1.0));
    assert_impulse(&result);
    let short = SimOptions {
        t_end: 0.5,
        ..options
    };
    let error = simulate_dae(&model.dae, &short).unwrap_err();
    assert!(error.to_string().contains("Need six samples"), "{error}");
}

fn assert_impulse(result: &rumoca_sim::SimResult) {
    let last = |name: &str| {
        let col = result.names.iter().position(|n| n == name).unwrap();
        *result.data[col].last().unwrap()
    };
    assert_eq!(last("info"), 0.0);
    for k in 1..=4 {
        assert!((last(&format!("a[{k}]")) - 1.0).abs() < 1e-12);
    }
    assert!((last("p[2]") - std::f64::consts::FRAC_PI_3).abs() < 1e-12);
}

#[test]
fn odd_length_preserves_the_status_output() {
    let source = SOURCE
        .replace("{0,1+time,0,-1-time}", "{0,1+time,0}")
        .replace("a[3], p[3]", "a[2], p[2]");
    let mut session = Session::default();
    session.add_document("Signal.mo", &source).unwrap();
    let model = session.compile_model("Signal.M").unwrap();
    let result = simulate_dae(
        &model.dae,
        &SimOptions {
            t_end: 0.1,
            ..Default::default()
        },
    )
    .unwrap();
    let column = result.names.iter().position(|name| name == "info").unwrap();
    assert!(!result.times.is_empty());
    assert!(result.data[column].iter().all(|value| *value == 1.0));
}

#[test]
fn strict_fft_binding_checks_the_complete_interface() {
    for (before, after) in [
        ("", ""),
        ("3*size", "2*size"),
        ("size(scratch,1)", "size(samples,1)"),
        ("magnitude, angle)", "angle, magnitude)"),
        ("Real angle[div", "Real angle[2+div"),
        ("ModelicaExternalC", "OtherLibrary"),
        ("pure function", "function"),
        ("ModelicaFFT_kiss_fftr", "other_transform"),
    ] {
        let mut session = Session::default();
        session
            .add_document("Signal.mo", &SOURCE.replace(before, after))
            .unwrap();
        let flat = session
            .compile_model_flat_strict_reachable_uncached_with_recovery("Signal.M")
            .unwrap();
        let wrapper = flat
            .functions
            .values()
            .find(|f| f.name.as_str() == "spectrum")
            .unwrap();
        assert_eq!(
            wrapper.external.is_none(),
            before.is_empty(),
            "{before} -> {after}"
        );
    }
}
