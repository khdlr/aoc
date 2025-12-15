use indicatif::ProgressIterator;
use itertools::Itertools;
// use rayon::iter::{IntoParallelIterator, ParallelIterator};
use std::{collections::BTreeSet, fs::read_to_string, str::FromStr, usize};

use regex::Regex;

struct Machine {
    target_state: u16,
    buttons: Vec<u16>,
}

fn check_recursive(current_state: u16, to_check: &[u16], pressed_already: u32) -> Option<u32> {
    if current_state == 0 {
        return Some(pressed_already);
    }
    if to_check.len() == 0 {
        return None;
    }
    let mut best_cost = None;
    if let Some(cost) = check_recursive(current_state, &to_check[1..], pressed_already) {
        best_cost = Some(cost);
    }
    if let Some(cost) = check_recursive(
        current_state ^ to_check[0],
        &to_check[1..],
        pressed_already + 1,
    ) {
        // Ugly conditional, could probably be made much more elegant with .or()/.and()/whatevs?
        if let Some(prev) = best_cost
            && cost < prev
        {
            best_cost = Some(cost);
        } else if best_cost == None {
            best_cost = Some(cost);
        }
    }

    return best_cost;
}

impl FromStr for Machine {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let mut target_state = 0;
        let mut buttons = vec![];

        let re_lights = Regex::new(r"\[([\.#]+)\]").unwrap();
        for light in re_lights.captures_iter(s) {
            target_state = 0;
            for (i, char) in light[1].chars().enumerate() {
                if char == '#' {
                    target_state |= 1 << i;
                }
            }
        }

        let re_buttons = Regex::new(r"\(([\d,]+)\)").unwrap();
        for button in re_buttons.captures_iter(s) {
            let mut button_mask = 0;
            for num in button[1].split(',') {
                let idx: u32 = num.parse().expect("Invalid int");
                button_mask |= 1 << idx;
            }
            buttons.push(button_mask);
        }

        Ok(Self {
            target_state,
            buttons,
        })
    }
}

impl Machine {
    fn solve(&self) -> Option<u32> {
        check_recursive(self.target_state, &self.buttons, 0)
    }
}

#[derive(Debug)]
struct MachineV2 {
    joltages: Vec<usize>,
    btn2row: Vec<Vec<usize>>,
    row2btn: Vec<Vec<usize>>,
}

impl FromStr for MachineV2 {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let mut btn2row = vec![];
        let mut joltages = vec![];
        let re_joltages = Regex::new(r"\{([\d,]+)\}").unwrap();
        for joltage in re_joltages.captures_iter(s) {
            for num in joltage[1].split(',') {
                joltages.push(num.parse().expect("Couldn't parse joltage"));
            }
        }

        let re_buttons = Regex::new(r"\(([\d,]+)\)").unwrap();
        for capture in re_buttons.captures_iter(s) {
            let button = capture[1]
                .split(',')
                .map(|n| n.parse().unwrap())
                .collect::<Vec<_>>();
            btn2row.push(button);
        }

        Ok(Self::new(joltages, btn2row))
    }
}

fn fmt_presses(arg: &Vec<Option<usize>>) -> String {
    arg.iter()
        .map(|&i| match i {
            Some(c) => format!("{c}"),
            None => String::from("?"),
        })
        .intersperse(String::from(" "))
        .collect()
}

impl MachineV2 {
    fn new(joltages: Vec<usize>, btn2row: Vec<Vec<usize>>) -> Self {
        let mut row2btn = vec![vec![]; joltages.len()];
        for (i, rows) in btn2row.iter().enumerate() {
            for &row in rows {
                row2btn[row].push(i);
            }
        }

        Self {
            joltages,
            btn2row,
            row2btn,
        }
    }

    fn solve_v2(&self) -> Option<usize> {
        let solution = self.solve_recurse(&self.joltages, &vec![None; self.btn2row.len()], 0);

        if let Some((cost, buttons)) = solution {
            // TODO: Test where it goes wrong!
            let mut jolt = vec![0; self.joltages.len()];
            for (btn, count) in buttons.iter().enumerate() {
                for &row in &self.btn2row[btn] {
                    jolt[row] += *count;
                }
            }
            if jolt != self.joltages {
                println!("(Non-)Solution: {buttons:?}");
                println!("{jolt:?} vs {:?}", self.joltages);
            }
            Some(cost)
        } else {
            None
        }
    }

    fn solve_recurse(
        &self,
        target: &Vec<usize>,
        presses: &Vec<Option<usize>>,
        depth: usize,
    ) -> Option<(usize, Vec<usize>)> {
        // let prefix = "| ".repeat(depth);
        //k println!("{prefix}Recursing with {} --> tgt = {target:?}", fmt_presses(presses));
        if target.iter().all(|&n| n == 0) {
            let cost = presses.iter().filter_map(|x| *x).sum::<usize>();
            let btns = presses.iter().map(|opt| opt.unwrap_or(0)).collect();
            //k println!("{prefix}Solved! With {cost} presses ({target:?})");
            return Some((cost, btns));
        }

        let mut min_heuristic = i64::MAX;
        let mut min_rows = BTreeSet::new();

        for (row, btns) in self.row2btn.iter().enumerate() {
            let btns: Vec<_> = btns.iter().filter(|&&btn| presses[btn] == None).collect();
            if btns.len() == 0 {
                continue;
            }

            let tgt = target[row] as i64;
            let heuristic: i64 = if btns.len() == 1 {
                1
            } else {
                ((tgt - btns.len() as i64 + 1)..=tgt)
                    .map(|x| x.max(1))
                    .product()
            };
            if heuristic < min_heuristic {
                min_rows = BTreeSet::from([(heuristic, target[row], row, btns)]);
                min_heuristic = heuristic;
            }
        }

        let Some((_, max_presses, best_row, possible_btns)) = min_rows.pop_first() else {
            return None;
        };

        //k println!("{prefix} possible btns: {possible_btns:?}");
        if possible_btns.len() == 1 {
            let btn = *possible_btns[0];
            // Single button determines row, yay!
            let mut next_target = target.clone();
            let mut next_presses = presses.clone();

            for &row in &self.btn2row[btn] {
                if next_target[row] < max_presses {
                    //k println!("{prefix}Giving up (unsatisfiable)");
                    return None;
                }
                next_target[row] -= max_presses;
            }
            next_presses[btn] = Some(max_presses);

            //k println!("{prefix}Forced Step: Pressing {btn} {max_presses} times");
            return self.solve_recurse(&next_target, &next_presses, depth + 1);
        } else {
            // Prefer buttons with many wires (they fill up joltage faster!)
            let btn = *self.row2btn[best_row]
                .iter()
                .filter(|b| presses[**b] == None)
                .max_by_key(|&&btn| self.btn2row[btn].len())
                .expect("No button in row for some reason!");

            //k println!("{prefix} best_row = {best_row}, max_presses = {max_presses}");

            // Save some allocations by re-using these...
            let mut next_target = target.clone();
            let mut next_presses = presses.clone();

            (0..=max_presses)
                .filter_map(|n| {
                    next_presses[btn] = Some(n);
                    for &row in &self.btn2row[btn] {
                        if target[row] < n {
                            break;
                        }
                        next_target[row] = target[row] - n;
                    }

                    //k println!("{prefix}Brute-Force Step: Pressing {btn} {n} times {next_target:?}");
                    self.solve_recurse(&next_target, &next_presses, depth + 1)
                })
                .min()
        }
    }
}

pub fn solve(path: &str) {
    let machines: Vec<Machine> = read_to_string(path)
        .unwrap()
        .lines()
        .map(Machine::from_str)
        .collect::<Result<Vec<Machine>, _>>()
        .expect("Couldn't parse machines!");

    let mut total_cost = 0;
    for machine in machines {
        total_cost += machine.solve().expect("Unsolvable machine!");
    }

    println!("Part 1: {total_cost}");

    let machines: Vec<MachineV2> = read_to_string(path)
        .unwrap()
        .lines()
        .map(MachineV2::from_str)
        .collect::<Result<Vec<MachineV2>, _>>()
        .expect("Couldn't parse machines!");

    let mut total_cost = 0;
    for machine in machines.iter().progress() {
        if let Some(cost) = machine.solve_v2() {
            total_cost += cost
        } else {
            println!("Unsolvable:");
            println!("{machine:?}");
        }
    }
    println!("Part 2: {total_cost}");
}
