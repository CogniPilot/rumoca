//! A carried array that passes through a conditional inside nested loops
//! stays in its own storage in the embedded C.
//!
//! The rotation below has the shape of a Givens re-triangularization: an
//! outer loop over columns, an inner loop over rows, and in it an `if` whose
//! true arm rewrites two rows of the carried `work` through whole-row
//! assignments (inner loops seeded from the carry) and then single elements,
//! while the `else` arm leaves `work` as it is. Each pass used to copy the
//! whole of `work` into the inner loop's seed, into each arm's result, into
//! the conditional's result and back into the carry. Kept in place, no copy
//! of the whole array runs inside the loops, and the results are the same
//! bits: the arithmetic is on small integers, so it is exact in binary32 and
//! the expected values below are computed independently here.

use super::cli_target_embedded_c_galec::build_and_run;

const MODEL: &str = "EmbeddedGalecCarryThroughBranch";

const FIXTURE: &str = "\
model EmbeddedGalecCarryThroughBranch
  function rotate
    input Real u;
    output Real root[6];
  protected
    Real work[7, 3];
    Real upperRow[3];
    Real scale;
  algorithm
    for r in 1:7 loop
      for c in 1:3 loop
        work[r, c] := u * (r - 2 * c) + c;
      end for;
    end for;
    for column in 1:3 loop
      for row in column + 1:7 loop
        scale := work[row, column];
        if scale > 0.0 then
          upperRow := {work[column, entry] for entry in 1:3};
          work[column, :] := upperRow + work[row, :];
          work[row, :] := work[row, :] - upperRow;
          work[row, column] := 0.0;
        end if;
      end for;
    end for;
    root := {work[1, 1], work[1, 2], work[2, 2], work[1, 3], work[2, 3], work[3, 3]};
  end rotate;

  constant Real samplePeriod = 0.1;
  input Real u;
  discrete output Real y[6](each start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    y = rotate(u);
  end when;
end EmbeddedGalecCarryThroughBranch;
";

const DRIVER: &str = "\
#include <stdio.h>
#include \"EmbeddedGalecCarryThroughBranch.h\"

static void probe(float u) {
    EmbeddedGalecCarryThroughBranchState state;
    EmbeddedGalecCarryThroughBranch_startup(&state);
    EmbeddedGalecCarryThroughBranch_recalibrate(&state);
    state.u = u;
    EmbeddedGalecCarryThroughBranch_dostep(&state);
    for (int k = 0; k < 6; ++k) {
        printf(\"%s%.1f\", k ? \" \" : \"\", (double)state.y[k]);
    }
    printf(\"\\n\");
}

int main(void) {
    probe(1.0f);
    probe(-1.0f);
    probe(2.0f);
    return 0;
}
";

/// The rotation of [`FIXTURE`] in exact integer arithmetic.
fn rotate(u: i64, at: OldRead) -> [i64; 6] {
    let mut work = [[0_i64; 3]; 7];
    for (r, row) in work.iter_mut().enumerate() {
        for (c, cell) in row.iter_mut().enumerate() {
            let (r, c) = (r as i64 + 1, c as i64 + 1);
            *cell = u * (r - 2 * c) + c;
        }
    }
    for column in 0..3 {
        for row in column + 1..7 {
            let before = work;
            let taken = work[row][column] > 0;
            if taken {
                let (upper, lower) = (work[column], work[row]);
                work[column] = std::array::from_fn(|entry| upper[entry] + lower[entry]);
                work[row] = std::array::from_fn(|entry| lower[entry] - upper[entry]);
                work[row][column] = 0;
            }
            if at == OldRead::AfterIf || (at == OldRead::LateInArm && taken) {
                let read = work[row][1].abs().clamp(1, 3) as usize - 1;
                work[row][2] += before[column][read];
            }
            // Every value is exact in binary32.
            assert!(work.iter().flatten().all(|cell| cell.abs() < 1 << 24));
        }
    }
    [
        work[0][0], work[0][1], work[1][1], work[0][2], work[1][2], work[2][2],
    ]
}

/// Where a pass of [`FIXTURE`] also reads `work` as it was before the pass.
#[derive(Clone, Copy, PartialEq, Eq)]
enum OldRead {
    Never,
    /// After the `if`, on every pass.
    AfterIf,
    /// At the end of the `if`'s true arm, after the arm's updates.
    LateInArm,
}

/// [`FIXTURE`] with the old value read at `at`, at a column taken from the
/// updated `work`. That read cannot move ahead of the update, so the pass
/// must keep the old array apart from the new one.
fn fixture(at: OldRead) -> String {
    const LAST_UPDATE: &str = "          work[row, column] := 0.0;\n";
    const END_IF: &str = "        end if;\n";
    const READ: &str = "          work[row, 3] := work[row, 3] + before[column, \
                        min(3, max(1, integer(abs(work[row, 2]))))];\n";
    let replace = |source: String, from: &str, to: &str| {
        assert_eq!(source.matches(from).count(), 1, "{from}");
        source.replace(from, to)
    };
    let tail = match at {
        OldRead::Never => return FIXTURE.to_string(),
        OldRead::AfterIf => format!("{LAST_UPDATE}{END_IF}{READ}"),
        OldRead::LateInArm => format!("{LAST_UPDATE}{READ}{END_IF}"),
    };
    let source = replace(
        FIXTURE.to_string(),
        "    Real scale;\n",
        "    Real scale;\n    Real before[7, 3];\n",
    );
    let source = replace(
        source,
        "        scale := work[row, column];\n",
        "        before := work;\n        scale := work[row, column];\n",
    );
    replace(source, &format!("{LAST_UPDATE}{END_IF}"), &tail)
}

/// The C loops, nested inside a loop of the generated code, that copy all 21
/// cells of `work` from one array to another.
fn whole_carry_copies_inside_loops(source: &str) -> usize {
    let mut depth = 0_usize;
    let mut loops: Vec<usize> = Vec::new();
    let mut copies = 0;
    for line in source.lines() {
        if line.contains("for (size_t k = 0; k < 21u; ++k) {") && !loops.is_empty() {
            copies += 1;
        }
        if line.contains("for (") && line.contains("_b0[0] = INT64_C(") {
            loops.push(depth);
        }
        depth += line.matches('{').count();
        depth -= line.matches('}').count();
        while loops.last().is_some_and(|&open| depth <= open) {
            loops.pop();
        }
    }
    copies
}

/// What [`DRIVER`] prints for [`rotate`].
fn expected(at: OldRead) -> String {
    [1, -1, 2]
        .into_iter()
        .map(|u| {
            let row: Vec<String> = rotate(u, at).iter().map(|v| format!("{v}.0")).collect();
            row.join(" ") + "\n"
        })
        .collect()
}

/// Run [`fixture`], check its values, and count its whole copies of `work`.
fn copies_with(at: OldRead) -> usize {
    let (generated, stdout) = build_and_run(MODEL, &fixture(at), DRIVER);
    assert_eq!(stdout, expected(at), "every bit must be kept:\n{generated}");
    whole_carry_copies_inside_loops(&generated)
}

#[test]
fn a_carry_kept_through_a_conditional_is_never_copied_inside_its_loops() {
    assert_eq!(copies_with(OldRead::Never), 0);
}

#[test]
fn a_carry_whose_old_value_is_read_after_the_conditional_is_copied() {
    assert_ne!(expected(OldRead::AfterIf), expected(OldRead::Never));
    assert!(copies_with(OldRead::AfterIf) > 0);
}

#[test]
fn a_carry_whose_old_value_is_read_late_in_an_arm_is_copied() {
    assert_ne!(expected(OldRead::LateInArm), expected(OldRead::Never));
    assert_ne!(expected(OldRead::LateInArm), expected(OldRead::AfterIf));
    assert!(copies_with(OldRead::LateInArm) > 0);
}

const SNAPSHOT_MODEL: &str = "EmbeddedGalecCarrySnapshot";

/// `kept` holds `work` as it was at the start of the last inner pass, and is
/// returned, so the row update after `kept := work` must not reach it.
const SNAPSHOT_FIXTURE: &str = "\
model EmbeddedGalecCarrySnapshot
  function sweep
    input Real u;
    output Real cells[30];
  protected
    Real work[5, 3];
    Real kept[5, 3];
    Integer first;
  algorithm
    first := 1;
    for r in 1:5 loop
      for c in 1:3 loop
        work[r, c] := u * (r - 2 * c) + c;
        kept[r, c] := r - u * c;
      end for;
    end for;
    for pass in 1:3 loop
      for row in 1:2 loop
        kept := work;
        work[row, :] := work[pass + 2, :] + work[row, :];
        work[row, :] := {min(60.0, max(-60.0, work[row, c])) for c in 1:3};
      end for;
      work[3, pass] := work[first, 2];
    end for;
    for r in 1:5 loop
      for c in 1:3 loop
        cells[(r - 1) * 3 + c] := work[r, c];
        cells[15 + (r - 1) * 3 + c] := kept[r, c];
      end for;
    end for;
  end sweep;

  constant Real samplePeriod = 0.1;
  input Real u;
  discrete output Real y[30](each start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    y = sweep(u);
  end when;
end EmbeddedGalecCarrySnapshot;
";

/// The sweep of [`SNAPSHOT_FIXTURE`] in exact integer arithmetic.
fn sweep(u: i64) -> Vec<i64> {
    let mut work: [[i64; 3]; 5] = std::array::from_fn(|r| {
        std::array::from_fn(|c| {
            let (r, c) = (r as i64 + 1, c as i64 + 1);
            u * (r - 2 * c) + c
        })
    });
    let mut kept = work;
    for pass in 0..3 {
        for row in 0..2 {
            kept = work;
            work[row] = std::array::from_fn(|c| (work[pass + 2][c] + work[row][c]).clamp(-60, 60));
        }
        work[2][pass] = work[0][1];
    }
    work.into_iter().chain(kept).flatten().collect()
}

#[test]
fn a_carry_snapshotted_on_each_pass_keeps_the_old_value() {
    let driver = DRIVER
        .replace(MODEL, SNAPSHOT_MODEL)
        .replace("k < 6", "k < 30");
    let (generated, stdout) = build_and_run(SNAPSHOT_MODEL, SNAPSHOT_FIXTURE, &driver);
    let expected: String = [1, -1, 2]
        .into_iter()
        .map(|u| {
            let cells: Vec<String> = sweep(u).iter().map(|v| format!("{v}.0")).collect();
            cells.join(" ") + "\n"
        })
        .collect();
    assert_eq!(stdout, expected, "every bit must be kept:\n{generated}");
}
