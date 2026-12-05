//! Tests of the instructions of the interpreter.
//!
//! The programs are bytes. Values are in 26.6 numbers, where one pixel is 64 units.

use super::*;

/// An interpreter with room for the tests.
fn interp() -> Interpreter {
    Interpreter::new(64, 32, 16, 4, 32, 1000)
}

/// Runs `program` on points that form a single contour.
fn run(itp: &mut Interpreter, pts: &[(i32, i32)], program: &[u8]) -> Result<(), HintError> {
    let points: Vec<Point> = pts.iter().map(|&(x, y)| Point { x, y }).collect();
    let on_curve = vec![true; points.len()];
    let contour_ends = vec![points.len().saturating_sub(1) as u16];
    itp.hint_glyph(&points, &on_curve, &contour_ends, program)
}

/// The current position of a point of the glyph zone.
fn cur(itp: &Interpreter, i: usize) -> (i32, i32) {
    let p = itp.zones[1].current[i];
    (p.x, p.y)
}

/// Whether a point is touched on x and on y.
fn touched(itp: &Interpreter, i: usize) -> (bool, bool) {
    let flags = itp.zones[1].flags[i];
    (
        flags.contains(PointFlag::TouchedX),
        flags.contains(PointFlag::TouchedY),
    )
}

/// Runs a program that leaves one value on the stack and returns it.
fn result_of(program: &[u8]) -> i32 {
    // PUSHB[0] 0 ; SWAP ; WS stores the top of the stack in storage 0.
    let mut bytecode = program.to_vec();
    bytecode.extend_from_slice(&[0xB0, 0x00, 0x23, 0x42]);
    let mut itp = interp();
    run(&mut itp, &[(0, 0)], &bytecode).unwrap();
    itp.read_storage(0).unwrap()
}

#[test]
fn deltap1_pops_the_point_first_and_then_the_argument() {
    let mut itp = interp();
    itp.ppem = 9;

    // The stack is argument, point, count. The argument 0x08 is +1 step, which is 64 / 2^3 = 8.
    // Point 0 moves from 100 to 108.
    let program = [0xB2, 0x08, 0x00, 0x01, 0x5D]; // PUSHB[2] 8 0 1 ; DELTAP1
    run(&mut itp, &[(100, 0)], &program).unwrap();
    assert_eq!(cur(&itp, 0).0, 108);
}

#[test]
fn deltap_does_nothing_at_another_size() {
    let mut itp = interp();
    itp.ppem = 10;
    let program = [0xB2, 0x08, 0x00, 0x01, 0x5D]; // The same as above
    run(&mut itp, &[(100, 0)], &program).unwrap();
    assert_eq!(cur(&itp, 0).0, 100);
}

#[test]
fn deltap_ranges_start_16_and_32_sizes_after_the_delta_base() {
    // DELTAP2 is for the sizes 25 to 40, and DELTAP3 for the sizes 41 to 56.
    for (opcode, ppem) in [(0x71, 25), (0x72, 41)] {
        let mut itp = interp();
        itp.ppem = ppem;
        let program = [0xB2, 0x08, 0x00, 0x01, opcode];
        run(&mut itp, &[(100, 0)], &program).unwrap();
        assert_eq!(cur(&itp, 0).0, 108, "opcode {opcode:#04x}");
    }
}

#[test]
fn deltap_steps_cover_minus_8_to_plus_8() {
    // The steps 0, 7, 8 and 15 are -8, -1, +1 and +8 steps.
    for (steps_value, expected) in [(0u8, -64), (7, -8), (8, 8), (15, 64)] {
        let mut itp = interp();
        itp.ppem = 9;
        let program = [0xB2, steps_value, 0x00, 0x01, 0x5D];
        run(&mut itp, &[(0, 0)], &program).unwrap();
        assert_eq!(cur(&itp, 0).0, expected, "steps value {steps_value}");
    }
}

#[test]
fn deltac_pops_the_index_first_and_then_the_argument() {
    let mut itp = interp();
    itp.cvt = vec![100, 200];
    itp.ppem = 9;
    // The stack is argument, index, count. Control value 1 gets +1 step.
    let program = [0xB2, 0x08, 0x01, 0x01, 0x73]; // PUSHB[2] 8 1 1 ; DELTAC1
    run(&mut itp, &[(0, 0)], &program).unwrap();
    assert_eq!(itp.cvt, vec![100, 208]);
}

#[test]
fn deltac_ignores_an_index_outside_of_the_table() {
    let mut itp = interp();
    itp.cvt = vec![100];
    itp.ppem = 9;
    let program = [0xB2, 0x08, 0x05, 0x01, 0x73];
    run(&mut itp, &[(0, 0)], &program).unwrap();
    assert_eq!(itp.cvt, vec![100]);
}

#[test]
fn wcvtp_with_an_index_far_outside_of_the_table_is_an_error() {
    let mut itp = interp();
    itp.cvt = vec![0i32; 4];

    // PUSHW[1] 20000 0 ; WCVTP
    let program = [0xB9, 0x4E, 0x20, 0x00, 0x00, 0x44];
    let result = run(&mut itp, &[(0, 0)], &program);

    assert_eq!(result, Err(HintError::InvalidCvtIndex(20000)));
    assert_eq!(itp.cvt.len(), 4, "the table did not grow");
}

#[test]
fn wcvtp_with_an_index_just_outside_of_the_table_grows_it() {
    let mut itp = interp();
    itp.cvt = vec![0i32; 4];
    // PUSHB[1] 4 77 ; WCVTP
    run(&mut itp, &[(0, 0)], &[0xB1, 0x04, 0x4D, 0x44]).unwrap();
    assert_eq!(itp.cvt, vec![0, 0, 0, 0, 77]);
}

#[test]
fn a_glyph_program_starts_with_round_to_grid() {
    let mut itp = interp();
    // Stand in for a `prep` program that selected round down to grid.
    itp.default_gs.round_state = RoundState::DownToGrid;

    // MDAP[1] rounds x = 48 to (48 + 32) & !63 = 64. Round down to grid would give 0.
    let program = [0x01, 0xB0, 0x00, 0x2F]; // SVTCA[x] ; PUSHB[0] 0 ; MDAP[1]
    run(&mut itp, &[(48, 0)], &program).unwrap();
    assert_eq!(cur(&itp, 0).0, 64);
}

#[test]
fn a_point_moves_when_the_vectors_are_perpendicular() {
    let mut itp = interp();
    // SVTCA[x] ; SFVTCA[y] makes the dot product of the vectors 0. MDAP[1] rounds x = 48 to 64
    // and moves the point by 16 along y.
    let program = [0x01, 0x04, 0xB0, 0x00, 0x2F];
    run(&mut itp, &[(48, 10)], &program).unwrap();

    assert_eq!(cur(&itp, 0), (48, 26));
    assert_eq!(touched(&itp, 0), (false, true));
}

#[test]
fn mdap_rounds_along_the_axis_of_the_vectors() {
    // Round to grid of 100 is (100 + 32) & !63 = 128.
    let mut itp = interp();
    run(&mut itp, &[(100, 100)], &[0x01, 0xB0, 0x00, 0x2F]).unwrap(); // SVTCA[x]
    assert_eq!(cur(&itp, 0), (128, 100));

    let mut itp = interp();
    run(&mut itp, &[(100, 100)], &[0x00, 0xB0, 0x00, 0x2F]).unwrap(); // SVTCA[y]
    assert_eq!(cur(&itp, 0), (100, 128));
}

#[test]
fn mdrp_raises_the_distance_to_the_minimum_distance_with_the_sign() {
    // MDRP[min, round] rounds a distance of 26 to 0 and raises it to the minimum distance 64, in the
    // direction of the original distance.
    for (x, expected) in [(26, 64), (-26, -64)] {
        let mut itp = interp();
        // PUSHB[0] 0 ; SRP0 ; PUSHB[0] 1 ; MDRP[min, round]
        let program = [0xB0, 0x00, 0x10, 0xB0, 0x01, 0xCC];
        run(&mut itp, &[(0, 0), (x, 0)], &program).unwrap();
        assert_eq!(cur(&itp, 1).0, expected, "original distance {x}");
    }
}

#[test]
fn mirp_uses_the_original_distance_if_the_control_value_is_too_far_off() {
    // MIRP[round] with the cut-in 68. Point 1 is at the original distance 90.
    let program = [0xB0, 0x00, 0x10, 0xB1, 0x01, 0x00, 0xE4];

    // The control value 64 is within the cut-in and is used.
    let mut itp = interp();
    itp.cvt = vec![64];
    run(&mut itp, &[(0, 0), (90, 0)], &program).unwrap();
    assert_eq!(cur(&itp, 1).0, 64);

    // The control value 192 is not. The original distance 90 is used and rounds to 64.
    let mut itp = interp();
    itp.cvt = vec![192];
    run(&mut itp, &[(0, 0), (90, 0)], &program).unwrap();
    assert_eq!(cur(&itp, 1).0, 64);
}

#[test]
fn mirp_without_the_round_flag_uses_the_original_distance_unrounded_if_the_control_value_is_off() {
    // MIRP with no flags. The control value 192 is beyond the cut-in, so the original distance 90
    // is used, without rounding.
    let program = [0xB0, 0x00, 0x10, 0xB1, 0x01, 0x00, 0xE0];
    let mut itp = interp();
    itp.cvt = vec![192];
    run(&mut itp, &[(0, 0), (90, 0)], &program).unwrap();
    assert_eq!(cur(&itp, 1).0, 90);

    // The control value 100 is within the cut-in and is used.
    let mut itp = interp();
    itp.cvt = vec![100];
    run(&mut itp, &[(0, 0), (90, 0)], &program).unwrap();
    assert_eq!(cur(&itp, 1).0, 100);
}

#[test]
fn ip_keeps_the_relative_position_between_two_points() {
    // SCFS moves point 1 from 10 to 12. Point 2 at 5 moves to 12 * 5 / 10 = 6.
    let mut itp = interp();
    let program = [
        0xB1, 0x01, 0x0C, 0x48, // PUSHB[1] 1 12 ; SCFS
        0xB0, 0x00, 0x11, // PUSHB[0] 0 ; SRP1
        0xB0, 0x01, 0x12, // PUSHB[0] 1 ; SRP2
        0xB0, 0x02, 0x39, // PUSHB[0] 2 ; IP
    ];
    run(&mut itp, &[(0, 0), (10, 0), (5, 0)], &program).unwrap();
    assert_eq!(cur(&itp, 2).0, 6);
}

#[test]
fn ip_between_reference_points_at_the_same_place_shifts_the_point() {
    // The reference points are both at 5 and point 0 moves by 3. Point 2 follows: 20 + 3 = 23.
    let mut itp = interp();
    let program = [
        0xB1, 0x00, 0x08, 0x48, // PUSHB[1] 0 8 ; SCFS
        0xB0, 0x00, 0x11, // SRP1
        0xB0, 0x01, 0x12, // SRP2
        0xB0, 0x02, 0x39, // IP
    ];
    run(&mut itp, &[(5, 0), (5, 0), (20, 0)], &program).unwrap();
    assert_eq!(cur(&itp, 2).0, 23);
}

#[test]
fn iup_interpolates_between_touched_points_and_shifts_the_others() {
    // SCFS touches points 0 and 2 and moves them to 8 and 40. IUP[x] puts point 1 between them and
    // moves point 3 with the nearest touched point, by 20.
    let mut itp = interp();
    let program = [
        0x01, // SVTCA[x]
        0xB1, 0x00, 0x08, 0x48, // PUSHB[1] 0 8 ; SCFS
        0xB1, 0x02, 0x28, 0x48, // PUSHB[1] 2 40 ; SCFS
        0x31, // IUP[x]
    ];
    run(&mut itp, &[(0, 0), (10, 0), (20, 0), (30, 0)], &program).unwrap();

    assert_eq!(cur(&itp, 1).0, 24);
    assert_eq!(cur(&itp, 3).0, 50);
    assert_eq!(
        touched(&itp, 0),
        (true, false),
        "a point is touched per axis"
    );
    assert!(
        !touched(&itp, 1).0,
        "IUP does not touch the points it moves"
    );
}

#[test]
fn flipping_a_range_of_points_stays_inside_the_zone() {
    let mut itp = interp();
    let program = [
        0xB1, 0x01, 0x03, 0x82, // PUSHB[1] 1 3 ; FLIPRGOFF: points 1 to 3 are off the curve
        0xB9, 0x00, 0x04, 0x03, 0xE8, 0x81, // PUSHW[1] 4 1000 ; FLIPRGON: points 4 to 1000
    ];
    run(&mut itp, &[(0, 0); 6], &program).unwrap();
    assert_eq!(itp.zones[1].flags.len(), 6, "the zone did not grow");

    let on = |i: usize| itp.zones[1].flags[i].contains(PointFlag::OnCurve);
    assert!(on(0) && !on(1) && !on(2) && !on(3) && on(4) && on(5));
}

#[test]
fn flippt_toggles_a_point() {
    let mut itp = interp();
    run(&mut itp, &[(0, 0), (1, 1)], &[0xB0, 0x01, 0x80]).unwrap(); // PUSHB[0] 1 ; FLIPPT
    assert!(itp.zones[1].flags[0].contains(PointFlag::OnCurve));
    assert!(!itp.zones[1].flags[1].contains(PointFlag::OnCurve));
}

#[test]
fn the_stack_has_room_for_a_few_entries_more_than_maxp_declares() {
    // The program pushes 6 values on a stack that `maxp` declares as 4.
    let mut itp = Interpreter::new(4, 32, 16, 4, 32, 1000);
    let program = [
        0x01, // SVTCA[x]
        0xB5, 0, 0, 0, 0, 0, 0, // PUSHB[5] with 6 bytes
        0x2F, 0x2F, 0x2F, 0x2F, 0x2F, 0x2F, // MDAP[1] six times
    ];
    run(&mut itp, &[(100, 0)], &program).unwrap();
    assert_eq!(cur(&itp, 0).0, 128);
}

#[test]
fn a_full_stack_is_an_error() {
    let mut itp = Interpreter::new(0, 0, 0, 0, 0, 1000);
    // The stack has 32 entries. PUSHB[7] pushes 8.
    let mut program = Vec::new();
    for _ in 0..5 {
        program.extend_from_slice(&[0xB7, 1, 2, 3, 4, 5, 6, 7, 8]);
    }
    assert_eq!(
        run(&mut itp, &[(0, 0)], &program),
        Err(HintError::StackOverflow)
    );
}

#[test]
fn a_stack_underflow_is_an_error() {
    let mut itp = interp();
    assert_eq!(
        run(&mut itp, &[(0, 0)], &[0x10]),
        Err(HintError::StackUnderflow)
    ); // SRP0
}

#[test]
fn a_control_value_index_outside_of_the_table_is_an_error() {
    let mut itp = interp();
    itp.cvt = vec![0i32; 2];
    // PUSHB[0] 200 ; RCVT
    let result = run(&mut itp, &[(0, 0)], &[0xB0, 0xC8, 0x45]);
    assert_eq!(result, Err(HintError::InvalidCvtIndex(200)));
}

#[test]
fn a_point_number_far_outside_of_the_zone_is_an_error() {
    let mut itp = interp();
    // PUSHW[0] 20000 ; GC[0]
    let result = run(&mut itp, &[(0, 0)], &[0xB8, 0x4E, 0x20, 0x46]);
    assert_eq!(result, Err(HintError::InvalidPointIndex(20000)));
}

#[test]
fn twilight_points_beyond_the_limit_are_an_error_and_not_a_panic() {
    let mut itp = interp();
    // SZP0 0 ; PUSHW[1] 20000 0 ; MIAP[0]
    let program = [0xB0, 0x00, 0x13, 0xB9, 0x4E, 0x20, 0x00, 0x00, 0x3E];
    itp.cvt = vec![64];
    let result = run(&mut itp, &[(0, 0)], &program);
    assert_eq!(result, Err(HintError::InvalidPointIndex(20000)));
}

#[test]
fn miap_in_the_twilight_zone_sets_the_original_and_the_current_position() {
    // Fonts made with ttfautohint read original twilight positions with GC[1]. MIAP[1] sets the
    // original position to 106 and the current position to (106 + 32) & !63 = 128.
    let mut itp = interp();
    let program = [
        0x00, // SVTCA[y]
        0xB1, 0, 106, 0x44, // PUSHB[1] 0 106 ; WCVTP: control value 0 is 106
        0xB0, 0, 0x13, // PUSHB[0] 0 ; SZP0: zp0 is the twilight zone
        0xB1, 1, 0, 0x3F, // PUSHB[1] 1 0 ; MIAP[1]: point 1, control value 0
    ];
    run(&mut itp, &[(0, 0)], &program).unwrap();
    assert_eq!(itp.zones[0].original[1].y, 106);
    assert_eq!(itp.zones[0].current[1].y, 128);
}

#[test]
fn mdap_does_not_change_original_positions_in_the_twilight_zone() {
    let mut itp = interp();
    let program = [
        0x00, // SVTCA[y]
        0xB1, 0, 106, 0x44, // control value 0 is 106
        0xB0, 0, 0x13, // zp0 is the twilight zone
        0xB1, 1, 0, 0x3F, // MIAP[1]: original 106, current 128
        0xB0, 1, 0x2E, // PUSHB[0] 1 ; MDAP[0] on the same point
    ];
    run(&mut itp, &[(0, 0)], &program).unwrap();
    assert_eq!(itp.zones[0].original[1].y, 106);
    assert_eq!(itp.zones[0].current[1].y, 128);
}

#[test]
fn md_measures_the_second_point_minus_the_first_point() {
    // MD[0] gives y(p2) - y(p1) = 10 - 74 = -64, and SHPIX moves point 2 by that: 200 - 64 = 136.
    let mut itp = interp();
    let program = [
        0x00, // SVTCA[y]
        0xB0, 2, // PUSHB[0] 2: the point for SHPIX
        0xB1, 0, 1,    // PUSHB[1] 0 1
        0x49, // MD[0]
        0x38, // SHPIX
    ];
    run(&mut itp, &[(0, 10), (0, 74), (0, 200)], &program).unwrap();
    assert_eq!(cur(&itp, 2), (0, 136));
}

#[test]
fn isect_takes_line_a_from_zp1_and_line_b_from_zp0() {
    // Line A through the glyph points 0 and 1 (zp1) is at y = 10. Line B through the twilight points
    // 0 and 1 (zp0) is at x = 40. Point 2 moves to (40, 10).
    let mut itp = interp();
    itp.zones[0].current[0] = Point { x: 40, y: 0 };
    itp.zones[0].current[1] = Point { x: 40, y: 100 };
    let program = [
        0xB0, 0, 0x13, // PUSHB[0] 0 ; SZP0: zp0 is the twilight zone (zp1 and zp2 stay at 1)
        0xB4, 2, 0, 1, 0, 1,    // PUSHB[4] 2 0 1 0 1: point, a0, a1, b0, b1
        0x0F, // ISECT
    ];
    run(&mut itp, &[(0, 10), (100, 10), (0, 0)], &program).unwrap();

    assert_eq!(cur(&itp, 2), (40, 10));
    assert_eq!(touched(&itp, 2), (true, true));
}

#[test]
fn isect_moves_to_the_middle_if_the_lines_are_parallel() {
    // The lines are parallel, so the point goes to the middle of the four points.
    let mut itp = interp();
    let program = [0xB4, 4, 0, 1, 2, 3, 0x0F]; // point 4, a = (0, 1), b = (2, 3)
    run(
        &mut itp,
        &[(0, 0), (100, 0), (0, 40), (100, 40), (0, 0)],
        &program,
    )
    .unwrap();
    assert_eq!(cur(&itp, 4), (50, 20));
}

#[test]
fn arithmetic_instructions_use_26_6_numbers() {
    // ADD and SUB
    assert_eq!(result_of(&[0xB1, 5, 3, 0x60]), 8);
    assert_eq!(result_of(&[0xB1, 5, 3, 0x61]), 2);
    // MUL is a * b / 64: 128 * 192 / 64 = 384
    assert_eq!(result_of(&[0xB1, 128, 192, 0x63]), 384);
    // DIV is a * 64 / b: 192 * 64 / 128 = 96
    assert_eq!(result_of(&[0xB1, 192, 128, 0x62]), 96);
    // Halves round away from zero: 0.5 gives 1 and -0.5 gives -1.
    assert_eq!(result_of(&[0xB1, 1, 128, 0x62]), 1);
    assert_eq!(result_of(&[0xB1, 1, 128, 0x62, 0x65]), -1);
    // NEG and ABS give 100, FLOOR gives 64 and CEILING gives 128.
    assert_eq!(result_of(&[0xB0, 100, 0x65, 0x64]), 100);
    assert_eq!(result_of(&[0xB0, 100, 0x66]), 64);
    assert_eq!(result_of(&[0xB0, 100, 0x67]), 128);
    // DIV by zero is an error.
    let mut itp = interp();
    let result = run(&mut itp, &[(0, 0)], &[0xB1, 5, 0, 0x62]);
    assert_eq!(result, Err(HintError::DivideByZero));
}

#[test]
fn stack_instructions_move_values() {
    // The stack is 1 2 3, and the result is the top value. SWAP gives 1 3 2.
    assert_eq!(result_of(&[0xB2, 1, 2, 3, 0x23]), 2);
    // ROLL gives 2 3 1.
    assert_eq!(result_of(&[0xB2, 1, 2, 3, 0x8A]), 1);
    // CINDEX 3 gives 1 2 3 1.
    assert_eq!(result_of(&[0xB2, 1, 2, 3, 0xB0, 3, 0x25]), 1);
    // MINDEX 3 gives 2 3 1.
    assert_eq!(result_of(&[0xB2, 1, 2, 3, 0xB0, 3, 0x26]), 1);
    // DEPTH pushes 3.
    assert_eq!(result_of(&[0xB2, 1, 2, 3, 0x24]), 3);
    // DUP ; POP leaves 1 2 3.
    assert_eq!(result_of(&[0xB2, 1, 2, 3, 0x20, 0x21]), 3);
}

#[test]
fn if_else_runs_one_branch_and_skips_data_of_pushes() {
    // The skipped branch pushes the bytes of EIF and ELSE, which must not end it.
    // A true condition runs the first branch.
    let branches = |condition: u8| -> i32 {
        let program = [
            0xB0, condition, // PUSHB[0] condition
            0x58,      // IF
            0xB1, 0, 1, 0x42, // PUSHB[1] 0 1 ; WS: storage 0 is 1
            0x1B, // ELSE
            0xB3, 0x59, 0x1B, 0x58, 0x59, // PUSHB[3] 0x59 0x1B 0x58 0x59 (4 bytes)
            0x59, // EIF
        ];
        let mut itp = interp();
        run(&mut itp, &[(0, 0)], &program).unwrap();
        itp.read_storage(0).unwrap()
    };
    assert_eq!(branches(1), 1);
    assert_eq!(branches(0), 0);
}

#[test]
fn a_function_is_defined_and_called() {
    let mut itp = interp();
    // FDEF 0: PUSHB[1] 0 42 ; WS ; ENDF
    let fpgm = [0xB0, 0, 0x2C, 0xB1, 0, 42, 0x42, 0x2D];
    itp.execute_fpgm(&fpgm).unwrap();
    assert_eq!(
        itp.fdefs[0].as_ref().unwrap().bytecode,
        vec![0xB1, 0, 42, 0x42]
    );

    // PUSHB[0] 0 ; CALL
    run(&mut itp, &[(0, 0)], &[0xB0, 0, 0x2B]).unwrap();
    assert_eq!(itp.read_storage(0), Some(42));

    // LOOPCALL with a count of 3
    run(&mut itp, &[(0, 0)], &[0xB1, 3, 0, 0x2A]).unwrap();
    assert_eq!(itp.read_storage(0), Some(42));
}

#[test]
fn calling_an_undefined_function_is_an_error() {
    let mut itp = interp();
    let result = run(&mut itp, &[(0, 0)], &[0xB0, 3, 0x2B]);
    assert_eq!(result, Err(HintError::UndefinedFunction(3)));
}

#[test]
fn a_function_that_calls_itself_is_an_error() {
    let mut itp = interp();
    // FDEF 0: PUSHB[0] 0 ; CALL ; ENDF
    itp.execute_fpgm(&[0xB0, 0, 0x2C, 0xB0, 0, 0x2B, 0x2D])
        .unwrap();
    let result = run(&mut itp, &[(0, 0)], &[0xB0, 0, 0x2B]);
    assert_eq!(result, Err(HintError::CallStackOverflow));
}

#[test]
fn a_jump_out_of_the_program_is_an_error() {
    let mut itp = interp();
    // PUSHW[0] -100 ; JMPR
    let result = run(&mut itp, &[(0, 0)], &[0xB8, 0xFF, 0x9C, 0x1C]);
    assert_eq!(result, Err(HintError::InvalidJump));
}

#[test]
fn an_endless_loop_is_stopped() {
    let mut itp = interp();
    // PUSHW[0] -3 ; JMPR jumps back to the start of the PUSHW.
    let program = [0xB8, 0xFF, 0xFD, 0x1C];
    let result = run(&mut itp, &[(0, 0)], &program);
    assert_eq!(result, Err(HintError::ExceededMaxInstructions));
}

/// Random programs end with `Ok` or an error, and do not panic.
///
/// The generator has a fixed seed. Test builds have overflow checks.
#[test]
fn random_programs_do_not_panic() {
    let mut state: u64 = 0x2545_F491_4F6C_DD1D;
    let mut next = move || {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        state
    };

    // The opcodes that the interpreter knows.
    let mut opcodes: Vec<u8> = (0x00..=0x8E).collect();
    opcodes.extend(0xC0..=0xFF);
    opcodes.retain(|op| ![0x2C, 0x89, 0x1C, 0x78, 0x79].contains(op));

    for _ in 0..4000 {
        let mut program = Vec::new();
        for _ in 0..(next() % 12 + 1) {
            // Values for the instruction, including large and negative ones.
            let pushes = next() % 7;
            if next() % 4 == 0 {
                program.push(0xB8 + pushes.min(7) as u8);
                for _ in 0..=pushes {
                    program.push(next() as u8);
                    program.push(next() as u8);
                }
            } else {
                program.push(0xB0 + pushes as u8);
                for _ in 0..=pushes {
                    program.push((next() % 40) as u8);
                }
            }
            program.push(opcodes[(next() % opcodes.len() as u64) as usize]);
        }

        let mut itp = interp();
        itp.cvt = vec![64, -64, 1000, i32::MAX, i32::MIN, 0, 7, 99];
        let points: Vec<(i32, i32)> = (0..10).map(|i| (i * 37 % 200, i * 91 % 150)).collect();
        let _ = run(&mut itp, &points, &program);
    }
}
