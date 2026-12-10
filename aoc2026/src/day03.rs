use anyhow::Result;
use std::{collections::BTreeSet, fs::read_to_string};

use crate::utils::grid::Grid;

pub fn solve(path: &str) -> Result<()> {
    let grid = Grid::from_str(&read_to_string(path).unwrap());

    grid.map(|c| *c == '#').print_braille();
    let mut count = 0;
    for (i, j) in grid
        .iter()
        .with_pos()
        .filter_map(|((i, j), &chr)| (chr == '#').then_some((i, j)))
    {
        for size in 1..(grid.width() - j) {
            let i2 = i + size;
            let j2 = j + size;
            if i2 >= grid.height() {
                break;
            }
            if grid[(i, j2)] == '#' && grid[(i2, j)] == '#' && grid[(i2, j2)] == '#' {
                count += 1;
            }
        }
    }

    println!("Task 1: {count}");

    // Task 2

    let points: BTreeSet<_> = grid
        .iter()
        .with_pos()
        .filter_map(|((i, j), &chr)| (chr == '#').then_some((i, j)))
        .collect();

    let mut count = 0;

    for &a in &points {
        for &b in &points {
            if a == b {
                continue;
            }

            let (i_a, j_a) = a;
            let (i_b, j_b) = b;
            let d_i = i_b - i_a;
            let d_j = j_b - j_a;

            let c = (i_b + d_j, j_b - d_i);
            if !points.contains(&c) {
                continue;
            }

            let d = (i_a + d_j, j_a - d_i);
            if !points.contains(&d) {
                continue;
            }

            count += 1;
        }
    }

    // We're counting every square 4 times - too lazy to figure out sophisticated filtering logic
    // now...
    count = count / 4;

    println!("Task 2: {count}");

    Ok(())
}
