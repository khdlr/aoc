use anyhow::Result;
use std::{collections::BTreeSet, fs::read_to_string};

fn legal_recurrence(code: &str, len: usize) -> bool {
    let chrs: Vec<char> = code.chars().collect();
    for offset in 0..len {
        let mut constraint = None;
        for i in (offset..chrs.len()).step_by(len) {
            if chrs[i] == '?' {
                continue;
            }
            if let Some(con) = constraint
                && con != chrs[i]
            {
                return false;
            }
            constraint = Some(chrs[i]);
        }
    }
    true
}

pub fn solve(path: &str) -> Result<()> {
    let input = read_to_string(path)?;
    let mut total = 0;
    for line in input.lines() {
        for len in 1..=line.len() {
            if legal_recurrence(line, len) {
                total += len;
                break;
            }
        }
    }
    println!("Part 1: {total}");

    let full_input = input.replace("\n", "");
    for len in 1..=full_input.len() {
        if legal_recurrence(&full_input, len) {
            println!("Part 2: {len}");
            break;
        }
    }
    Ok(())
}
