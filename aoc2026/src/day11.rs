use std::fs::read_to_string;

use anyhow::Result;

pub fn solve(path: &str) -> Result<()> {
    let _input = read_to_string(path)?;
    Ok(())
}
