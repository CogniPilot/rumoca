use super::{column, compile};
use crate::{SimOptions, simulate_dae};

/// A sampled clause reads an input that a `for`-loop equation binds to a value
/// another sampled clause changes at the same tick. Inside one tick an ordinary
/// read consumes this tick's value (MLS Appendix B; SPEC_0046 SDO-001), so each
/// meter must count the first step, as the same binding written outside a loop
/// does. A loop-bound reader that sees the entry value lags one tick for good.
#[test]
fn loop_bound_readers_see_this_ticks_value() {
    let dae = compile(
        concat!(
            "model LoopBound\n",
            "  model Meter\n",
            "    input Real load;\n",
            "    discrete Real count(start=0, fixed=true);\n",
            "  algorithm\n",
            "    when sample(1, 1) then\n",
            "      count := pre(count) + (if load > 0.5 then 1 else 0);\n",
            "    end when;\n",
            "  end Meter;\n",
            "  model Machine\n",
            "    discrete Real state(start=0, fixed=true);\n",
            "    Real working = if state > 0.5 then 1 else 0;\n",
            "  algorithm\n",
            "    when sample(1, 1) then\n",
            "      state := 1;\n",
            "    end when;\n",
            "  end Machine;\n",
            "  function sumAt\n",
            "    input Real x[:];\n",
            "    input Real place[size(x, 1)];\n",
            "    input Real wanted;\n",
            "    output Real y;\n",
            "  algorithm\n",
            "    y := 0;\n",
            "    for i in 1:size(x, 1) loop\n",
            "      if abs(place[i] - wanted) < 0.5 then\n",
            "        y := y + x[i];\n",
            "      end if;\n",
            "    end for;\n",
            "  end sumAt;\n",
            "  Machine machine[2];\n",
            "  Meter direct(load = machine[1].working);\n",
            "  Meter element[2];\n",
            "  Meter reduced[2];\n",
            "  Meter shifted[4] \"Two equations per loop pass, one at an offset index\";\n",
            "  Meter counted[2] \"Bound to the sampled variable itself\";\n",
            "  Meter located[2] \"Bound to a function of array comprehensions\";\n",
            "equation\n",
            "  for k in 1:2 loop\n",
            "    element[k].load = machine[k].working;\n",
            "    reduced[k].load = max(machine.working);\n",
            "  end for;\n",
            "  for k in 1:2 loop\n",
            "    shifted[k].load = machine[k].working;\n",
            "    shifted[2 + k].load = machine[3 - k].working;\n",
            "  end for;\n",
            "  for k in 1:2 loop\n",
            "    counted[k].load = machine[k].state;\n",
            "    located[k].load = sumAt({machine[b].working for b in 1:2}, {b for b in 1:2}, k);\n",
            "  end for;\n",
            "end LoopBound;\n",
        ),
        "LoopBound",
    );
    let result = simulate_dae(
        &dae,
        &SimOptions {
            t_end: 3.5,
            dt: Some(0.5),
            max_wall_seconds: Some(10.0),
            ..SimOptions::default()
        },
    )
    .expect("the sampled meters should simulate");
    let direct = column(&result, "direct.count");
    for name in [
        "element[1].count",
        "element[2].count",
        "reduced[1].count",
        "reduced[2].count",
        "shifted[1].count",
        "shifted[2].count",
        "shifted[3].count",
        "shifted[4].count",
        "counted[1].count",
        "counted[2].count",
        "located[1].count",
        "located[2].count",
    ] {
        let count = column(&result, name);
        for (k, time) in result.times.iter().enumerate() {
            let want = time.floor();
            assert!(
                (direct[k] - want).abs() < 1e-12,
                "direct.count at t={time} is {} but {want} ticks saw the machine working",
                direct[k]
            );
            assert!(
                (count[k] - want).abs() < 1e-12,
                "{name} at t={time} is {} but {want} ticks saw the machine working; \
                 the loop-bound input was read before this tick's update: {name}={count:?}",
                count[k]
            );
        }
    }
}
