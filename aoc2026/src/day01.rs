use anyhow::Result;
use dashmap::DashMap;
use rayon::prelude::*;
use std::fs::read_to_string;

pub fn solve(path: &str) -> Result<()> {
    let counts: DashMap<_, _> = read_to_string(path)
        .unwrap()
        .par_lines()
        .map(|line| line.parse::<i64>().expect("Couldn't parse int"))
        .fold(
            || DashMap::new(),
            |acc, num| {
                *acc.entry(num).or_insert(0) += 1;
                acc
            },
        )
        .reduce(
            || DashMap::new(),
            |acc, part| {
                for (num, count) in part {
                    *acc.entry(num).or_insert(0) += count
                }
                acc
            },
        );

    // Part 1
    let mut iter = counts.iter().map(|entry| (*entry.key(), *entry.value()));

    let mut top3: Vec<_> = (&mut iter).take(3).collect();

    for entry in iter {
        top3.push(entry);
        top3.sort_unstable_by_key(|(_num, count)| -*count);
        top3.pop();
    }

    let res = top3
        .iter()
        .map(|(num, _count)| num)
        .fold(1, |acc, num| acc * num);

    println!("Part 1: {res:?}");

    // Part 2
    let mut iter = counts.iter().map(|entry| (*entry.key(), *entry.value()));

    let mut top3: Vec<_> = (&mut iter).take(3).collect();

    for entry in iter {
        top3.push(entry);
        top3.sort_unstable_by_key(|(_num, count)| *count);
        top3.pop();
    }

    let res = top3
        .iter()
        .map(|(num, _count)| num)
        .fold(1, |acc, num| acc * num);

    println!("Part 2: {res:?}");
    Ok(())
}
