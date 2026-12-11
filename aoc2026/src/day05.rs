use std::{
    collections::{BTreeMap, BTreeSet},
    fs::read_to_string,
};

use anyhow::Result;
use regex::Regex;

#[derive(Clone, PartialEq, Eq, Copy, Debug)]
enum Instruction {
    Append(i64),
    Mul(i64),
    Div(i64),
    Repl(i64, i64),
    Oct,
    Bksp,
}

impl Instruction {
    pub fn parse(inp: &str) -> Self {
        let mut chars = inp.chars();
        let head = (&mut chars).next().expect("Empty instruction");
        match head {
            '*' => Instruction::Mul(chars.collect::<String>().parse().expect("Illegal Mul")),
            '/' => Instruction::Div(chars.collect::<String>().parse().expect("Illegal Div")),
            'o' => Instruction::Oct,
            'b' => Instruction::Bksp,
            _ => {
                let parts: Vec<i64> = inp
                    .split("->")
                    .map(|num| num.parse().expect("Couldn't parse"))
                    .collect();
                match parts.len() {
                    1 => Instruction::Append(parts[0]),
                    2 => Instruction::Repl(parts[0], parts[1]),
                    _ => panic!("Illegal opcode: {inp}"),
                }
            }
        }
    }

    pub fn apply(&self, operand: i64) -> i64 {
        match *self {
            Instruction::Append(val) => 10 * operand + val,
            Instruction::Mul(val) => operand * val,
            Instruction::Div(val) => operand / val,
            Instruction::Repl(a, b) => {
                let rep = operand.to_string();
                rep.replace(&a.to_string(), &b.to_string())
                    .parse()
                    .expect("Illegal Repl operation")
            }
            Instruction::Oct => format!("{operand:o}")
                .parse()
                .expect("Illegal Oct operation"),
            Instruction::Bksp => operand / 10,
        }
    }
}

#[derive(Debug)]
struct MicrowaveISA {
    pub ops: Vec<Instruction>,
}

impl MicrowaveISA {
    pub fn parse(spec: &str) -> Self {
        let re = Regex::new(r"\[([^\]]+)\]").unwrap();
        let ops = re
            .captures_iter(spec)
            .map(|cap| Instruction::parse(&cap[1]))
            .collect();

        Self { ops }
    }
}

pub fn solve(path: &str) -> Result<()> {
    let isa = MicrowaveISA::parse(&read_to_string(path)?);
    println!("{isa:?}");

    let mut visited = BTreeMap::new();
    let mut open = BTreeSet::from([0]);
    visited.insert(0, 0);
    while let Some(current) = open.pop_first() {
        let cost = visited[&current];
        if cost >= 3 {
            continue;
        }
        for op in &isa.ops {
            let next = op.apply(current);
            if !visited.contains_key(&next) {
                visited.insert(next, cost + 1);
                open.insert(next);
            }
        }
    }

    let part1: i64 = visited.keys().sum();
    println!("Part 1: {part1}");

    let mut visited = BTreeMap::new();
    let mut open = BTreeSet::from([0]);
    visited.insert(0, 0);
    while let Some(current) = open.pop_first() {
        let cost = visited[&current];
        for op in &isa.ops {
            let next = op.apply(current);
            // Cannot visit nodes > 10_000
            if next >= 10_000 {
                continue;
            }
            if !visited.contains_key(&next) {
                visited.insert(next, cost + 1);
                open.insert(next);
            }
        }
    }

    let part2: i64 = visited.keys().sum();
    println!("Part 2: {part2}");

    Ok(())
}
