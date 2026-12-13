use prse::Parse;
use std::fs::read_to_string;

use anyhow::Result;

#[derive(Debug, Parse)]
#[prse = "Seed: {seed}\nPassword start: {start}\nPassword length: {len}"]
struct Input {
    seed: String,
    start: i64,
    len: i64,
}

fn password_char(seed: &Vec<char>, full_idx: i64, depth: usize) -> char {
    let s = seed.len() as i64;
    if full_idx < s {
        return seed[full_idx as usize];
    }

    let i = full_idx - s;
    // All index calculations below are in no-prefix space
    let n = (1 + (1 + 8 * i).isqrt()) / 2;
    let before_step = n * (n - 1) / 2;

    let pos_in_tgt = i - before_step;
    let pos_in_src = n - pos_in_tgt - 1;

    let source_char = n - 1 + pos_in_src;
    return password_char(seed, source_char, depth + 1);
}

pub fn solve(path: &str) -> Result<()> {
    let input = Input::from_str(&read_to_string(path)?)?;
    let seed: Vec<_> = input.seed.chars().collect();

    print!("Part 1: ");
    for idx in input.start..input.start + input.len {
        print!("{}", password_char(&seed, idx - 1, 0));
    }

    println!();

    print!("Part 2: ");
    for idx in input.start..input.start + input.len {
        print!("{}", password_char(&seed, 100000000000000 + idx - 1, 0));
    }
    println!();
    Ok(())
}
