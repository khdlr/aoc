use anyhow::Result;
use prse::Parse;
use std::{
    collections::{BTreeMap, BTreeSet},
    fs::read_to_string,
};

use crate::utils::grid::Grid;

#[derive(Debug, Parse)]
#[prse = "{from}-{to:,:}"]
struct Connection {
    from: i32,
    to: Vec<i32>,
}

pub fn solve(path: &str) -> Result<()> {
    let input = read_to_string(path)?;
    let mut neighbors: BTreeMap<i32, BTreeSet<i32>> = BTreeMap::new();
    for line in input.lines() {
        let conn = Connection::from_str(line)?;
        for to in conn.to {
            neighbors.entry(conn.from).or_default().insert(to);
            neighbors.entry(to).or_default().insert(conn.from);
        }
    }

    // Find a random corner
    let corner = neighbors
        .iter()
        .filter_map(|(a, b)| (b.len() == 2).then_some(*a))
        .next()
        .expect("Grid has no corners!");

    let size = neighbors.len().isqrt() as i32;
    let mut pos: BTreeMap<i32, (i32, i32)> = BTreeMap::new();
    let mut grid = Grid::filled(-1, size, size);

    // First half of antidiagonals
    for ad in 0..=2 * (size - 1) + 1 {
        for i in 0..=ad {
            let j = ad - i;
            if j >= size || i >= size {
                continue;
            }
            let candidates: Vec<i32> = match (i, j) {
                (0, 0) => neighbors.keys().cloned().collect(),
                (0, _) => neighbors[&grid[(i, j - 1)]].iter().cloned().collect(),
                (_, 0) => neighbors[&grid[(i - 1, j)]].iter().cloned().collect(),
                (_, _) => neighbors[&grid[(i - 1, j)]]
                    .intersection(&neighbors[&grid[(i, j - 1)]])
                    .cloned()
                    .collect(),
            };

            let yedge = (i == 0) || (i == size - 1);
            let xedge = (j == 0) || (j == size - 1);
            let tgt_neighbors = match (yedge, xedge) {
                (true, true) => 2,                  // Corner
                (false, true) | (true, false) => 3, // Edge
                (false, false) => 4,                // Interior
            };

            let candidates: Vec<_> = candidates
                .into_iter()
                .filter(|c| !pos.contains_key(&c))
                .filter(|c| neighbors[&c].len() == tgt_neighbors)
                .collect();
            pos.insert(candidates[0], (i, j));
            grid[(i, j)] = candidates[0];
        }
    }

    println!("Part 1: {}", grid[(size / 2, size / 2)]);

    let (i1, j1) = pos[&1];
    let (i2, j2) = pos[&2];
    let (i3, j3) = pos[&3];

    let (u1, v1) = (47, 30);
    let (u2, v2) = (29, 59);
    let (u3, v3) = (56, 35);

    // Calculate affine transformation:
    // [ i ] --> [ a b ] * [ i ] + [ e ]
    // [ j ] --> [ c d ] * [ j ] + [ f ]
    //
    // Did it by hand... :)

    let (it, jt) = pos[&2026];
    println!("{},{}", 60 - it, 66 - jt);

    Ok(())
}
