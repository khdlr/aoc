use std::{
    collections::{BTreeMap, BTreeSet},
    fs::read_to_string,
};

use anyhow::Result;
use priority_queue::PriorityQueue;

use crate::utils::grid::Grid;

pub fn flood_fill(grid: &Grid<bool>, seed: (i32, i32)) -> BTreeSet<(i32, i32)> {
    let mut open = BTreeSet::from([seed]);
    let mut included = open.clone();
    while let Some((ci, cj)) = open.pop_first() {
        for (i, j) in [(ci - 1, cj), (ci + 1, cj), (ci, cj - 1), (ci, cj + 1)] {
            if included.contains(&(i, j)) {
                continue;
            }
            if grid.get((i, j)) == Some(false) {
                open.insert((i, j));
                included.insert((i, j));
            }
        }
    }
    included
}

fn astar(grid: &Grid<bool>, robots: &Vec<(i32, i32)>, shelters: &Vec<(i32, i32)>) -> usize {
    // Assumption: just one shelter reachable per robot
    let mut total_cost: usize = 0;

    for &robot in robots {
        let reachable = flood_fill(&grid, robot);
        let reachable_shelters: Vec<_> =
            shelters.iter().filter(|c| reachable.contains(*c)).collect();
        assert!(reachable_shelters.len() == 1);
        let shelter = *reachable_shelters[0];

        let mut open = PriorityQueue::new();
        let mut closed = BTreeSet::new();
        let mut g_map = BTreeMap::new();
        open.push(robot, 0);
        g_map.insert(robot, 0);

        while let Some((node, cost)) = open.pop() {
            let (ci, cj) = node;
            if node == shelter {
                total_cost += cost;
                break;
            }
            closed.insert(node);

            for next in [(ci - 1, cj), (ci + 1, cj), (ci, cj - 1), (ci, cj + 1)] {
                if grid.get(next) != Some(false) {
                    continue;
                }
                if closed.contains(&next) {
                    continue;
                }
                let g: usize = g_map[&node] + 1;
                if open.contains(&next) && g >= g_map[&next] {
                    continue;
                }
                g_map.insert(next.clone(), g);

                let f =
                    g + (shelter.0 - next.0).abs() as usize + (shelter.1 - next.1).abs() as usize;
                open.push(next, f);
            }
        }
    }

    total_cost
}

pub fn solve(path: &str) -> Result<()> {
    let input = read_to_string(path)?;
    let grids: Vec<_> = input
        .split("\n\n")
        .map(|grid| Grid::from_str(grid))
        .collect();

    let mut product = 1;
    for grid in grids {
        grid.print_map(|c| match c {
            '#' => '█',
            '.' => ' ',
            '@' => '🯅',
            'S' => '⌂',
            _ => panic!(),
        });
        let robots: Vec<_> = grid
            .iter()
            .with_pos()
            .filter_map(|(pos, c)| (*c == '@').then_some(pos))
            .collect();
        let shelters: Vec<_> = grid
            .iter()
            .with_pos()
            .filter_map(|(pos, c)| (*c == 'S').then_some(pos))
            .collect();
        let grid = grid.map(|c| *c == '#');

        product *= astar(&grid, &robots, &shelters);
        // grid.print_braille();
    }
    println!("Part 1: {product}");

    Ok(())
}
