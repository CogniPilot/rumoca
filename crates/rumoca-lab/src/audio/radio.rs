//! Mono PCM buffers for Rumoca.Audio. One independent receiver per utterance.
audio_kernel!(radio_pitch);
audio_kernel!(radio_window);
audio_kernel!(radio_receiver);

fn emphasis(samples: &[f32]) -> Vec<f32> {
    use radio_pitch as pitch;
    let value = pitch::y_slot("value").unwrap();
    let advance = pitch::y_slot("advance").unwrap();
    let mut y = [0.; pitch::Y_LEN];
    let mut out = Vec::with_capacity(samples.len());
    let mut position = 0.;
    while position < samples.len().saturating_sub(1) as f64 {
        let i = position as usize;
        let p = [position, samples[i].into(), samples[i + 1].into()];
        pitch::refresh_algebraics(0., &mut y, &p).expect("RadioPitch layout");
        out.push(y[value] as f32);
        position += y[advance];
    }
    out
}

fn window(samples: &[f32]) -> Result<(&[f32], usize, usize), &'static str> {
    use radio_window as clip;
    let mut y = [0.; clip::Y_LEN];
    let slot = |name| clip::y_slot(name).expect("RadioWindow output");
    let length = samples.len() as f64;
    clip::refresh_algebraics(0., &mut y, &[length, 0., length]).expect("RadioWindow layout");
    let threshold = y[slot("threshold")];
    let voiced = |x: &f32| f64::from(x.abs()) >= threshold;
    let first = samples.iter().position(voiced).ok_or("Silent speech")?;
    let end = samples.iter().rposition(voiced).unwrap() + 1;
    clip::refresh_algebraics(0., &mut y, &[length, first as f64, end as f64])
        .expect("RadioWindow layout");
    let data = &samples[y[slot("startIndex")] as usize..y[slot("endIndex")] as usize];
    if !(y[slot("minimum")]..=y[slot("maximum")]).contains(&(data.len() as f64)) {
        return Err("Invalid line duration");
    }
    Ok((
        data,
        y[slot("padding")] as usize,
        y[slot("frames")] as usize,
    ))
}

/// Filter a 24 kHz voice and pad it to the recorded bank's cue boundaries.
pub fn samples(input: &[f32], cheer: bool, seed: u32) -> Result<Vec<f32>, &'static str> {
    use radio_receiver as receiver;
    if !input.iter().all(|x| x.is_finite()) {
        return Err("Invalid voice samples");
    }
    let resampled;
    let voice = if cheer {
        resampled = emphasis(input);
        &resampled[..]
    } else {
        input
    };
    let (signal, padding, frames) = window(voice)?;
    let power = signal.iter().map(|&x| f64::from(x).powi(2)).sum::<f64>();
    let rms = (power / signal.len() as f64).sqrt();
    let state = ["nextSeed", "nextHiss", "nextDc", "nextLow", "nextFiltered"]
        .map(|name| receiver::y_slot(name).expect("RadioReceiver state"));
    let value = receiver::y_slot("value").expect("RadioReceiver output");
    let mut output = Vec::with_capacity(frames);
    let mut y = [0.; receiver::Y_LEN];
    let mut p = [0., frames as f64, rms, 0., seed.into(), 0., 0., 0., 0.];
    for i in 0..frames {
        p[0] = i as f64;
        p[3] = signal
            .get(i.wrapping_sub(padding))
            .copied()
            .unwrap_or_default()
            .into();
        receiver::refresh_algebraics(0., &mut y, &p).expect("RadioReceiver layout");
        p[4..].copy_from_slice(&state.map(|slot| y[slot]));
        output.push(y[value] as f32);
    }
    Ok(output)
}

#[cfg(all(target_arch = "wasm32", feature = "scene"))]
#[wasm_bindgen::prelude::wasm_bindgen(js_name = radioSamples)]
pub fn radio_samples(
    input: &[f32],
    cheer: bool,
    seed: u32,
) -> Result<Vec<f32>, wasm_bindgen::JsError> {
    samples(input, cheer, seed).map_err(wasm_bindgen::JsError::new)
}

#[cfg(test)]
mod tests {
    use super::samples;

    #[test]
    fn separate_lines_have_independent_filters_and_quiet_cue_boundaries() {
        let voice: Vec<_> = (0..24_000).map(|i| (i as f32 * 0.1).sin()).collect();
        let normal = samples(&voice, false, 123).unwrap();
        assert_eq!(normal.len(), 25_920);
        assert_eq!(&normal[..240], &[0.; 240]);
        assert_eq!(&normal[normal.len() - 240..], &[0.; 240]);
        let excited = samples(&voice, true, 123).unwrap();
        assert_eq!(excited.len() % 240, 0);
        assert!(excited.len() < normal.len());
        assert_eq!(normal, samples(&voice, false, 123).unwrap());
        assert_ne!(normal, samples(&voice, false, 124).unwrap());
    }

    #[test]
    fn bad_takes_never_enter_the_playback_queue() {
        for input in [
            vec![],
            vec![0.; 8_000],
            vec![0.4; 512],
            vec![0.2; 120_001],
            vec![f32::NAN; 10_000],
        ] {
            assert!(samples(&input, false, 1).is_err());
        }
    }
}
