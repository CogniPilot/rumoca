use super::*;

#[test]
fn every_order_samples_the_same_bits_as_the_modelica_polynomial() {
    for order in Order::ALL {
        for (left, right) in [
            (1.0, -2.0),
            (-0.0, 0.0),
            (0.0, -0.0),
            (f64::from_bits(1), -f64::MIN_POSITIVE),
        ] {
            let mut history = History::new(1);
            history.restart(1.0, &[left], &[1.], 0.5);
            let step = Step {
                end: 1.5,
                h: 0.5,
                order,
            };
            let mut trial = Differences::new(1);
            history.prepare(step, &mut trial).unwrap();
            trial
                .extend(&[right], &[0.25], &mut [0.0], &mut [0.0])
                .unwrap();
            history.accept(step, &mut trial);
            for time in [1.0, 1.0_f64.next_up(), 1.25, 1.5_f64.next_down(), 1.5] {
                let [a, b] = kernels::sample_coordinates([1.0, 1.5, time]);
                let degree = order.index() as i64;
                let mut weights = [0.0; 2 * WEIGHTS.len()];
                grid::array_weights(degree, b, &mut weights).unwrap();
                let reference =
                    grid::array_interpolate(degree, left, history.rows[0], &weights, a).unwrap();
                let mut sample = [f64::NAN];
                history.sample(time, &mut sample).unwrap();
                assert_eq!(
                    sample[0].to_bits(),
                    reference.to_bits(),
                    "{order:?} at {time}"
                );
            }
        }
    }
}
