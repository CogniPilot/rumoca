use std::ffi::{CStr, c_char, c_int};
use std::hint::black_box;
use std::time::Instant;

include!("layout.rs");

const COUNT: usize = 20_000;
const COEFFICIENTS: usize = 3 * 13;

unsafe extern "C" {
    static Rumoca_Astronomy_Type2StateQuery_default_p: [f64; P_LEN];
    fn Rumoca_Astronomy_Type2StateQuery_refresh_algebraics(
        time: f64,
        y: *mut f64,
        p: *const f64,
    ) -> c_int;
    fn Rumoca_Astronomy_Type2StateQuery_y_slot(name: *const c_char) -> c_int;
    fn Rumoca_Astronomy_Type2StateQuery_p_slot(name: *const c_char) -> c_int;
}

struct Layout {
    epoch: usize,
    midpoint: usize,
    radius: usize,
    coefficients: usize,
    state: [usize; 6],
}

impl Layout {
    fn read() -> Self {
        let p = |name: &CStr| {
            let slot = unsafe { Rumoca_Astronomy_Type2StateQuery_p_slot(name.as_ptr()) };
            usize::try_from(slot).expect("native query parameter slot")
        };
        let y = |name: &CStr| {
            let slot = unsafe { Rumoca_Astronomy_Type2StateQuery_y_slot(name.as_ptr()) };
            usize::try_from(slot).expect("native query output slot")
        };
        let layout = Self {
            epoch: p(c"tdb"),
            midpoint: p(c"midpoint"),
            radius: p(c"radius"),
            coefficients: p(c"coefficients"),
            state: [y(c"px"), y(c"py"), y(c"pz"), y(c"vx"), y(c"vy"), y(c"vz")],
        };
        assert!(
            [layout.epoch, layout.midpoint, layout.radius]
                .into_iter()
                .all(|slot| slot < P_LEN)
        );
        assert!(layout.coefficients + COEFFICIENTS <= P_LEN);
        assert!(layout.state.into_iter().all(|slot| slot < Y_LEN));
        layout
    }
}

struct Record {
    epoch: f64,
    parameters: [f64; P_LEN],
}

impl Record {
    fn parse(layout: &Layout, mut words: std::str::SplitWhitespace<'_>) -> Self {
        let mut next = || {
            words
                .next()
                .expect("record field")
                .parse::<f64>()
                .expect("valid record field")
        };
        let epoch = next();
        let mut parameters = unsafe { Rumoca_Astronomy_Type2StateQuery_default_p };
        parameters[layout.midpoint] = next();
        parameters[layout.radius] = next();
        let start = layout.coefficients;
        for coefficient in &mut parameters[start..start + COEFFICIENTS] {
            *coefficient = next();
        }
        assert!(words.next().is_none());
        Self { epoch, parameters }
    }

    fn evaluate(&mut self, epoch: f64, slot: usize, state: &mut [f64; Y_LEN]) {
        self.parameters[slot] = epoch;
        let success = unsafe {
            Rumoca_Astronomy_Type2StateQuery_refresh_algebraics(
                epoch,
                state.as_mut_ptr(),
                self.parameters.as_ptr(),
            )
        };
        assert_eq!(success, 0);
    }
}

fn time_queries(layout: &Layout, window: &mut [Record]) -> (f64, f64) {
    assert!(
        window
            .windows(2)
            .all(|records| records[0].epoch < records[1].epoch)
    );
    let mut row = 0;
    let mut state = [0.; Y_LEN];
    let mut checksum = 0.;
    let start = Instant::now();
    for i in 0..COUNT {
        let epoch = black_box(600. * i as f64 - 1_000_000.);
        let later_record = window
            .get(row + 1)
            .is_some_and(|record| epoch >= record.epoch);
        if epoch < window[row].epoch || later_record {
            row = window.partition_point(|record| record.epoch <= epoch) - 1;
        }
        window[row].evaluate(epoch, layout.epoch, &mut state);
        checksum += black_box(layout.state.map(|slot| state[slot]))
            .into_iter()
            .sum::<f64>();
    }
    (start.elapsed().as_secs_f64() / COUNT as f64, checksum)
}

fn main() {
    let path = std::env::args_os()
        .nth(1)
        .expect("decoded Modelica records");
    let data = std::fs::read_to_string(path).expect("read decoded Modelica records");
    let layout = Layout::read();
    let mut window = Vec::new();
    let mut state = [0.; Y_LEN];
    for line in data.lines() {
        let mut words = line.rsplit('|').next().unwrap_or(line).split_whitespace();
        match words.next() {
            Some("native-sample") => {
                let mut record = Record::parse(&layout, words);
                let epoch = record.epoch;
                record.evaluate(epoch, layout.epoch, &mut state);
                print!("sample {epoch}");
                for slot in layout.state {
                    print!(" {:.17e}", state[slot]);
                }
                println!();
            }
            Some("window") => window.push(Record::parse(&layout, words)),
            _ => {}
        }
    }
    assert!(!window.is_empty());
    black_box(time_queries(&layout, &mut window));
    for _ in 0..5 {
        let (elapsed, checksum) = time_queries(&layout, &mut window);
        println!("cached {elapsed:.17e} {checksum:.17e}");
    }
}
