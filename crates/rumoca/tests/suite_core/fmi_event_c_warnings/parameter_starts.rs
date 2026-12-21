//! A parameter set before initialization reaches a discrete start that reads
//! it (MLS §4.5, §8.6): the start is the discrete value before the
//! initialization instant, so it follows the set like a state's start does,
//! whether it is declared as `start` or as an initial equation.

use super::initial_relations::{FMI2, FMI3};
use super::pulse_lifecycle::xml_attribute;
use super::*;

#[test]
fn generated_fmi_c_assigns_a_discrete_start_from_a_parameter_set_before_initialization() {
    for (model, samples) in [
        ("DiscreteStartLate", "0"),
        ("DiscreteStartParameter", "1"),
        ("DiscreteInitialParameter", "1"),
    ] {
        for target in ["fmi2", "fmi3"] {
            let work = tempfile::tempdir().unwrap();
            let (sources, units) = render(work.path(), model, target);
            let xml =
                std::fs::read_to_string(sources.parent().unwrap().join("modelDescription.xml"))
                    .unwrap();
            let (identity, variable) = if target == "fmi2" {
                (b"guid".as_slice(), b"ScalarVariable".as_slice())
            } else {
                (b"instantiationToken".as_slice(), b"Float64".as_slice())
            };
            let reference = |name| xml_attribute(&xml, variable, b"valueReference", Some(name));
            let driver = DRIVER
                .replace("@ABI@", if target == "fmi2" { FMI2 } else { FMI3 })
                .replace(
                    "@IDENTITY@",
                    &xml_attribute(&xml, b"fmiModelDescription", identity, None),
                )
                .replace(
                    "@IDENTIFIER@",
                    &xml_attribute(&xml, b"ModelExchange", b"modelIdentifier", None),
                )
                .replace("@P@", &reference("p"))
                .replace("@Q@", &reference("q"))
                .replace("@H@", &reference("h"))
                .replace("@SAMPLES@", samples);
            run_driver(
                work.path(),
                &sources,
                &units,
                target,
                &driver,
                &format!("{model} discrete start from a set parameter"),
            );
            assert_eq!(
                xml_attribute(&xml, variable, b"initial", Some("h")),
                "calculated",
                "{model} {target}: the start of h is not its value"
            );
        }
    }
}

/// For p = 1 and p = 3: q = 2p, the state starts at q, and h starts at q
/// and counts the samples at time 0 (one, or none where the first sample is
/// later), so h = 2p + @SAMPLES@ after initialization.
const DRIVER: &str = r#"
#include <stdio.h>
#include <stdlib.h>
@ABI@
#define CHECK(c) do { if (!(c)) { printf("failed at %d\n", __LINE__); return 1; } } while (0)
int main(void) {
    for (int run = 0; run < 2; ++run) {
        double p = run ? 3.0 : 1.0, q = -1, h = -1, x = -1;
        Instance c = instantiate("@IDENTITY@");
        CHECK(c != NULL);
        CHECK(set_real(c, @P@, p) == 0);
        CHECK(initialize(c));
        CHECK(get_real(c, @Q@, &q) == 0 && q == 2 * p);
        CHECK(states(c, &x) == 0 && x == 2 * p);
        CHECK(get_real(c, @H@, &h) == 0);
        if (h != 2 * p + @SAMPLES@) { printf("p=%g h=%g\n", p, h); return 1; }
        release(c);
    }
    return 0;
}
"#;
