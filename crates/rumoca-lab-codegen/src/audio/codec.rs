//! Pack interleaved Modelica sound samples as a single gapless Ogg Opus stream.
use super::RATE;
use anyhow::{Result, ensure};
use ogg::writing::{PacketWriteEndInfo as End, PacketWriter};
use opus::{Application, Bitrate, Channels, Encoder};

const FRAME: usize = RATE / 50;
const SERIAL: u32 = 1;

pub(super) fn encode(channels: u16, samples: &[f32]) -> Result<Vec<u8>> {
    let layout = match channels {
        1 => Channels::Mono,
        2 => Channels::Stereo,
        _ => anyhow::bail!("Expected one or two channels"),
    };
    let mut encoder = Encoder::new(RATE as u32, layout, Application::Audio)?;
    encoder.set_bitrate(Bitrate::Bits(if channels == 1 { 96_000 } else { 144_000 }))?;
    let skip = u16::try_from(encoder.get_lookahead()?)?;
    let mut header = b"OpusHead".to_vec();
    header.extend([1, channels as u8]);
    header.extend(skip.to_le_bytes());
    header.extend((RATE as u32).to_le_bytes());
    header.extend([0, 0, 0]); // zero gain, mono/stereo mapping family
    let mut writer = PacketWriter::new(Vec::new());
    writer.write_packet(header, SERIAL, End::EndPage, 0)?;
    writer.write_packet(
        b"OpusTags\x06\0\0\0Rumoca\0\0\0\0".to_vec(),
        SERIAL,
        End::EndPage,
        0,
    )?;

    let channels = usize::from(channels);
    ensure!(
        !samples.is_empty() && samples.len().is_multiple_of(channels),
        "invalid PCM frame count"
    );
    // Flush encoder delay, then trim padding by publishing the exact final
    // granule. This also preserves the interval of short, looping clips.
    let end = samples.len() / channels + usize::from(skip);
    let mut pcm = vec![0.; FRAME * channels];
    let mut packet = [0u8; 1275];
    for start in (0..end).step_by(FRAME) {
        let input = &samples[(start * channels).min(samples.len())..];
        let count = pcm.len().min(input.len());
        pcm[..count].copy_from_slice(&input[..count]);
        pcm[count..].fill(0.);
        let bytes = encoder.encode_float(&pcm, &mut packet)?;
        let granule = (start + FRAME).min(end);
        let boundary = if granule == end {
            End::EndStream
        } else if granule.is_multiple_of(RATE) {
            End::EndPage
        } else {
            End::NormalPacket
        };
        writer.write_packet(packet[..bytes].to_vec(), SERIAL, boundary, granule as u64)?;
    }
    Ok(writer.into_inner())
}

#[cfg(test)]
mod tests {
    use super::*;
    use ogg::reading::PacketReader;
    use std::io::Cursor;

    #[test]
    fn opus_granules_preserve_partial_frames_and_stereo() -> Result<()> {
        for (channels, length) in [(1, 7201), (1, RATE), (2, 130560)] {
            let samples = vec![0.07; length * usize::from(channels)];
            let bytes = encode(channels, &samples)?;
            assert_eq!(bytes, encode(channels, &samples)?);
            let mut reader = PacketReader::new(Cursor::new(bytes));
            let head = reader.read_packet_expected()?.data;
            assert!(head.starts_with(b"OpusHead"));
            assert_eq!(head[9], channels as u8);
            let delay = u16::from_le_bytes([head[10], head[11]]);
            assert!(reader.read_packet_expected()?.data.starts_with(b"OpusTags"));
            let end = final_granule(&mut reader)?;
            assert_eq!(end, length as u64 + u64::from(delay));
        }
        Ok(())
    }

    /// The granule position of the stream's last packet.
    fn final_granule(reader: &mut PacketReader<Cursor<Vec<u8>>>) -> Result<u64> {
        let mut end = 0;
        while let Some(packet) = reader.read_packet()? {
            if packet.last_in_stream() {
                end = packet.absgp_page();
            }
        }
        Ok(end)
    }
}
