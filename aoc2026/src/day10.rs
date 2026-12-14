use std::{
    cmp::Reverse,
    collections::{BTreeMap, BTreeSet},
    fs::read_to_string,
    io::stdin,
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
        open.push(robot, Reverse(0));
        g_map.insert(robot, 0);

        while let Some((node, cost)) = open.pop() {
            let (ci, cj) = node;
            if node == shelter {
                total_cost += g_map[&node];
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
                open.push(next, Reverse(f));
            }
        }
    }

    total_cost
}

fn astar_broadcast(
    grid: &Grid<bool>,
    robots: &Vec<(i32, i32)>,
    shelters: &Vec<(i32, i32)>,
) -> usize {
    let mut heuristic = grid.map(|_| None);
    for &shelter in shelters {
        heuristic[shelter] = Some(0);
        let mut queue = BTreeSet::from([(shelter, 0)]);
        while let Some(((si, sj), cost)) = queue.pop_first() {
            for next in [(si - 1, sj), (si + 1, sj), (si, sj - 1), (si, sj + 1)] {
                if grid.get(next) == Some(false) {
                    let Some(h) = heuristic.get(next) else {
                        continue;
                    };
                    if h == None || cost + 1 < h.unwrap() {
                        heuristic[next] = Some(cost + 1);
                        queue.insert((next, cost + 1));
                    }
                }
            }
        }
    }
    let heuristic = heuristic.map(|h| h.unwrap_or(0));

    // let viz = grid.map(|t| if *t { '█' } else { ' ' });
    let mut mapped_shelters = vec![];
    for &robot in robots {
        let reachable = flood_fill(&grid, robot);
        let reachable_shelters: Vec<_> =
            shelters.iter().filter(|c| reachable.contains(*c)).collect();
        assert!(reachable_shelters.len() == 1);
        mapped_shelters.push(*reachable_shelters[0]);
    }
    let shelters = mapped_shelters;

    let mut open = PriorityQueue::new();
    let mut closed = BTreeSet::new();
    let mut g_map = BTreeMap::<Vec<(i32, i32)>, usize>::new();
    open.push(robots.clone(), Reverse(0));
    g_map.insert(robots.clone(), 0);

    while let Some((positions, _cost)) = open.pop() {
        /*
        viz.print_overlay(|pos| {
            if positions.contains(&pos) {
                Some('🯅')
            } else if shelters.contains(&pos) {
                Some('⌂')
            } else {
                None
            }
        });
        */
        if positions.iter().zip(shelters.iter()).all(|(n, s)| *n == *s) {
            return g_map[&positions];
        }
        closed.insert(positions.clone());

        for (di, dj) in [(-1, 0), (1, 0), (0, -1), (0, 1)] {
            let shifted: Vec<(i32, i32)> = positions
                .iter()
                .map(|(i, j)| {
                    if let Some(false) = grid.get((i + di, j + dj)) {
                        (i + di, j + dj)
                    } else {
                        (*i, *j)
                    }
                })
                .collect();
            if closed.contains(&shifted) {
                continue;
            }
            let g: usize = g_map[&positions] + 1;
            if open.contains(&shifted) && g >= g_map[&shifted] {
                continue;
            }
            g_map.insert(shifted.clone(), g);

            let h = shifted
                .iter()
                .map(|&s| heuristic[s])
                .max()
                .expect("No robots for some reason!?") as usize;
            let f = g + h;
            open.push(shifted, Reverse(f));
        }
    }

    0
}

pub fn solve(path: &str) -> Result<()> {
    let input = read_to_string(path)?;
    let grids: Vec<_> = input
        .split("\n\n")
        .map(|grid| Grid::from_str(grid))
        .collect();

    let mut product = 1;
    let mut product2 = 1;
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
        let bc = astar_broadcast(&grid, &robots, &shelters);
        println!("Broadcast mode: {bc}");
        product2 *= bc;
        // grid.print_braille();
    }
    println!("Part 1: {product}");
    println!("Part 2: {product2}");

    Ok(())
}
