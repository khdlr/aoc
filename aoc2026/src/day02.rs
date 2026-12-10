use std::collections::HashMap;
use std::fs::read_to_string;

use anyhow::Result;

pub fn solve(path: &str) -> Result<()> {
    let seq = "roygbv";
    let mut dist: HashMap<(char, char), i64> = HashMap::new();
    for (i, ci) in seq.chars().enumerate() {
        for (j, cj) in seq.chars().enumerate() {
            dist.insert((ci, cj), (j as i64 - i as i64 + 12 - 1) % 6 + 1);
        }
    }

    assert_eq!(dist[&('r', 'r')], 6);
    assert_eq!(dist[&('r', 'y')], 2);
    assert_eq!(dist[&('b', 'o')], 3);

    let mut current = 'r';
    let mut total = 0;
    let program = read_to_string(path)?.trim().to_owned();
    for next in program.chars() {
        let stepsize = dist[&(current, next)];
        total += stepsize;
        current = next;
    }

    println!("Part 1 Total: {total}");

    let mut sorted: Vec<char> = program.chars().collect();
    sorted.sort_by_key(|&c| -dist[&('r', c)]);

    let mut current = 'r';
    let mut total = 0;
    for next in sorted {
        let stepsize = dist[&(current, next)];
        total += stepsize;
        current = next;
    }

    println!("Part 2 Total: {total}");

    Ok(())
}
