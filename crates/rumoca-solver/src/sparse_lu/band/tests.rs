use super::*;

#[test]
fn fixed_and_dynamic_strides_preserve_the_generated_substitution() {
    const N: usize = 16;
    for (below, above) in [(0, 0), (0, 1), (1, 1), (2, 2), (3, 3), (1, 4)] {
        let coordinates: Vec<_> = (0..N)
            .flat_map(|j| (j.saturating_sub(above)..=(j + below).min(N - 1)).map(move |i| (i, j)))
            .collect();
        let mut pattern = Pattern::in_order(N, &coordinates);
        pattern.order.reverse();
        let mut band = BandFactors::try_new(pattern).unwrap();
        // Packing can reverse an asymmetric band. Force an exchange in
        // the first column of the accepted order.
        let first = band.order[0] as usize - 1;
        let values = coordinates
            .iter()
            .map(|&(i, j)| match (i, j) {
                (i, j) if i != j => -1.0,
                (i, _) if below != 0 && i == first => 0.0,
                _ => 12.0,
            })
            .collect::<Vec<_>>();
        band.refactor(&values);
        assert!(band.usable());
        if below != 0 {
            assert_ne!(band.pivots[0], 1);
        }
        let mut actual = std::array::from_fn::<_, N, _>(|i| i as f64);
        let mut reference = actual;
        assert!(band.solve_band((band.height, band.below), &mut reference));
        assert!(band.solve_in_place(&mut actual));
        assert_eq!(actual.map(f64::to_bits), reference.map(f64::to_bits));
    }
}
