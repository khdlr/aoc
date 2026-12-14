use crate::utils::grid::Grid;
use anyhow::Result;
use itertools::{Itertools, repeat_n};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs::read_to_string,
};

fn flood_fill(grid: &Grid<char>, seed_i: i32, seed_j: i32) -> BTreeSet<(i32, i32)> {
    let mut open = BTreeSet::from([(seed_i, seed_j)]);
    let mut included = open.clone();
    while let Some((ci, cj)) = open.pop_first() {
        for (i, j) in [(ci - 1, cj), (ci + 1, cj), (ci, cj - 1), (ci, cj + 1)] {
            if included.contains(&(i, j)) {
                continue;
            }
            if grid.get((i, j)) == Some('.') {
                open.insert((i, j));
                included.insert((i, j));
            }
        }
    }
    included
}

fn possible_placements<'a>(
    grid: &Grid<char>,
    i: i32,
    j: i32,
    orient_map: &'a BTreeMap<String, Vec<char>>,
) -> &'a Vec<char> {
    let top = match grid.get((i - 1, j)) {
        Some('F') | Some('|') | Some('7') => 'W',
        Some('-') | Some('#') | Some('L') | Some('J') | None => 'N',
        Some('.') => '?',
        Some(err) => panic!("Can't have {err} as a neighbor!"),
    };

    let bottom = match grid.get((i + 1, j)) {
        Some('J') | Some('|') | Some('L') => 'W',
        Some('-') | Some('#') | Some('7') | Some('F') | None => 'N',
        Some('.') => '?',
        Some(err) => panic!("Can't have {err} as a neighbor!"),
    };

    let left = match grid.get((i, j - 1)) {
        Some('F') | Some('-') | Some('L') => 'W',
        Some('|') | Some('#') | Some('7') | Some('J') | None => 'N',
        Some('.') => '?',
        Some(err) => panic!("Can't have {err} as a neighbor!"),
    };

    let right = match grid.get((i, j + 1)) {
        Some('7') | Some('-') | Some('J') => 'W',
        Some('|') | Some('#') | Some('F') | Some('L') | None => 'N',
        Some('.') => '?',
        Some(err) => panic!("Can't have {err} as a neighbor!"),
    };

    let check = format!("{top}{bottom}{left}{right}");
    &orient_map[&check]
    // possible replacements
    // let repl = match (top, bottom, left, right) {
    //     (_, _, 'N', 'N') | ('W', 'W', _, _) => vec!['|'],
    //     ('N', 'N', _, _) | (_, _, 'W', 'W') => vec!['-'],
    //     (_, 'N', _, 'N') | ('W', _, 'W', _) => vec!['J'],
    //     ('N', _, _, 'N') | (_, 'W', 'W', _) => vec!['7'],
    //     (_, 'N', 'N', _) | ('W', _, _, 'W') => vec!['L'],
    //     ('N', _, 'N', _) | (_, 'W', _, 'W') => vec!['F'],
    //     ('N', _, _, _) => vec!['-', '7', 'F'],
    //     (_, 'N', _, _) => vec!['-', 'J', 'L'],
    //     (_, _, 'N', _) => vec!['|', 'F', 'L'],
    //     (_, _, _, 'N') => vec!['|', '7', 'J'],
    //     ('W', _, _, _) => vec!['|', 'J', 'L'],
    //     (_, 'W', _, _) => vec!['|', '7', 'F'],
    //     (_, _, 'W', _) => vec!['-', '7', 'J'],
    //     (_, _, _, 'W') => vec!['-', 'F', 'L'],
    //     (_, _, _, _) => vec!['-', '|', 'F', 'L', '7', 'J'],
    // };
}

fn single_loop(grid: &Grid<char>) -> bool {
    // grid.print_map(viz);
    let mut visited = grid.map(|&c| c == '#');
    let first_wire = grid
        .iter()
        .with_pos()
        .filter_map(|(p, c)| (*c != '#').then_some(p))
        .next()
        .expect("No wire on board!");
    let mut open = BTreeSet::from([first_wire]);

    while let Some((i, j)) = open.pop_first() {
        let check = match grid[(i, j)] {
            '|' => [(i - 1, j), (i + 1, j)],
            '-' => [(i, j - 1), (i, j + 1)],
            'L' => [(i - 1, j), (i, j + 1)],
            'J' => [(i - 1, j), (i, j - 1)],
            '7' => [(i + 1, j), (i, j - 1)],
            'F' => [(i + 1, j), (i, j + 1)],
            c => panic!("Cannot check for {c} ({i},{j})"),
        };
        for pos in check {
            if !visited[pos] {
                open.insert(pos);
                visited[pos] = true;
            }
        }
    }

    visited.iter().all(|c| *c)
}

fn has_trivial_local_loops(
    grid: &Grid<char>,
    seed: &BTreeSet<(i32, i32)>,
    full_cycle_len: usize,
) -> bool {
    let mut visited = grid.map(|&c| c == '#');
    for &seed_point in seed {
        if visited[seed_point] {
            continue;
        }
        let mut open = BTreeSet::from([seed_point]);
        let mut open_ends = 0;
        let mut cycle_len = 0;

        while let Some((i, j)) = open.pop_first() {
            cycle_len += 1;
            let check = match grid[(i, j)] {
                '|' => vec![(i - 1, j), (i + 1, j)],
                '-' => vec![(i, j - 1), (i, j + 1)],
                'L' => vec![(i - 1, j), (i, j + 1)],
                'J' => vec![(i - 1, j), (i, j - 1)],
                '7' => vec![(i + 1, j), (i, j - 1)],
                'F' => vec![(i + 1, j), (i, j + 1)],
                '.' => {
                    open_ends += 1;
                    vec![]
                }
                c => panic!("Cannot check for {c} ({i},{j})"),
            };
            for pos in check {
                if !visited[pos] {
                    open.insert(pos);
                    visited[pos] = true;
                }
            }
        }
        if open_ends == 0 && cycle_len < full_cycle_len {
            return true;
        }
        // println!("Legal ({open_ends}, {cycle_len} wires)");
    }
    return false;
}

fn viz(c: &char) -> char {
    match c {
        '|' => '│',
        '-' => '─',
        'F' => '┌',
        '7' => '┐',
        'L' => '└',
        'J' => '┘',
        '.' => '░',
        '#' => '↯',
        _ => panic!("Illegal char on board!"),
    }
}

fn solver_step(
    grid: &Grid<char>,
    orient_map: &BTreeMap<String, Vec<char>>,
) -> Vec<(i32, i32, char)> {
    let mut diff = Vec::new();
    for i in 0..grid.height() {
        for j in 0..grid.width() {
            let chr = grid[(i, j)];
            if chr != '.' {
                continue;
            }

            let next = possible_placements(grid, i, j, orient_map);
            if next.len() == 1 {
                diff.push((i, j, next[0]));
            }
        }
    }
    diff
}

fn local_dfs(
    grid: &mut Grid<char>,
    area: &BTreeSet<(i32, i32)>,
    orient_map: &BTreeMap<String, Vec<char>>,
) -> Vec<BTreeMap<(i32, i32), char>> {
    let mut area = area.clone();
    if let Some((i, j)) = area.pop_first() {
        let nodes = possible_placements(&grid, i, j, orient_map);
        let mut solutions = vec![];
        for &node in nodes {
            grid[(i, j)] = node;
            let mut sub_solutions = local_dfs(grid, &area, orient_map);
            for solution in &mut sub_solutions {
                solution.insert((i, j), node);
            }
            solutions.append(&mut sub_solutions);
        }
        grid[(i, j)] = '.';
        return solutions;
    } else {
        return vec![BTreeMap::new()];
    }
}

fn dfs(
    grid: &mut Grid<char>,
    area: &BTreeSet<(i32, i32)>,
    orient_map: &BTreeMap<String, Vec<char>>,
) -> Option<Vec<(i32, i32, char)>> {
    let mut area = area.clone();
    if let Some((i, j)) = area.pop_first() {
        let nodes = possible_placements(&grid, i, j, orient_map);
        for &node in nodes {
            if (i, j) == (0, 4) {
                println!("Trying {node} at {i},{j}");
            }
            grid[(i, j)] = node;
            if let Some(mut solution) = dfs(grid, &area, orient_map) {
                solution.push((i, j, node));
                return Some(solution);
            }
        }
        grid[(i, j)] = '.';
        return None;
    } else {
        if single_loop(&grid) {
            return Some(vec![]);
        } else {
            return None;
        }
    }

    None
}

fn score(grid: &Grid<char>) -> i64 {
    grid.iter()
        .with_pos()
        .map(|((i, j), &chr)| {
            let base_score = match chr {
                '|' => 2,
                '-' => 3,
                'F' => 5,
                '7' => 7,
                'L' => 11,
                'J' => 13,
                '.' | '#' => 0,
                _ => panic!("Illegal Tile scored!"),
            };
            (1 + i + 1000 * j) as i64 * base_score
        })
        .sum()
}

pub fn solve(path: &str) -> Result<()> {
    let input = read_to_string(path)?;
    let mut grid = Grid::from_str(input);

    let chars = [
        ('|', ['W', 'W', 'N', 'N']),
        ('-', ['N', 'N', 'W', 'W']),
        ('L', ['W', 'N', 'N', 'W']),
        ('7', ['N', 'W', 'W', 'N']),
        ('J', ['W', 'N', 'W', 'N']),
        ('F', ['N', 'W', 'N', 'W']),
    ];
    let mut orient_map = BTreeMap::<String, Vec<char>>::new();
    for check in repeat_n(['W', 'N', '?'].iter().copied(), 4).multi_cartesian_product() {
        let check_str = check.iter().collect::<String>();
        orient_map.insert(check_str, vec![]);
        for (char, boundary) in &chars {
            if check
                .iter()
                .zip(boundary)
                .all(|(&c, &b)| c == b || c == '?')
            {
                orient_map
                    .entry(check.iter().collect::<String>())
                    .or_default()
                    .push(*char);
            } else {
            }
        }
    }
    let orient_map = orient_map;

    loop {
        let diff = solver_step(&grid, &orient_map);
        if diff.len() == 0 {
            break;
        }
        for (i, j, chr) in diff {
            grid[(i, j)] = chr;
        }
    }

    grid.print_map(viz);
    println!("Part 1: {}", score(&grid));

    // Find length of full cycle
    let full_cycle_len: usize = grid.iter().filter(|c| **c != '#').count();

    // Find connected components
    let mut components = Vec::<BTreeSet<(i32, i32)>>::new();
    while let Some((i, j)) = grid
        .iter()
        .with_pos()
        .filter_map(|(p, c)| {
            (*c == '.' && !components.iter().any(|comp| comp.contains(&p))).then_some(p)
        })
        .next()
    {
        components.push(flood_fill(&grid, i, j))
    }

    // Prune immediate loop-closures
    let mut component_solutions = vec![];
    loop {
        let num_components = components.len();
        println!(
            "Starting pruning iteration with {} components.",
            components.len()
        );
        component_solutions.clear();
        components = components
            .into_iter()
            .filter(|component| {
                let local_solutions = local_dfs(&mut grid, &component, &orient_map);
                let local_solutions_len = local_solutions.len();

                let loop_free_solutions = local_solutions
                    .into_iter()
                    .filter(|sol| {
                        for ((i, j), c) in sol {
                            grid[(*i, *j)] = *c;
                        }
                        !has_trivial_local_loops(&grid, component, full_cycle_len)
                    })
                    .collect::<Vec<_>>();
                // println!(
                //     "Found {local_solutions_len} --> {} loop-free",
                //     loop_free_solutions.len()
                // );

                if loop_free_solutions.len() == 0 {
                    println!("Impossible component:");
                    grid.map(viz)
                        .print_overlay(|(i, j)| component.contains(&(i, j)).then_some('Ü'));
                    panic!();
                }
                if loop_free_solutions.len() == 1 {
                    // Commit -- leave wires on board and remove component from pruning iteration
                    for (&(i, j), &c) in loop_free_solutions[0].iter() {
                        grid[(i, j)] = c;
                    }
                    false
                } else {
                    // Clean-up and keep component for next iteration
                    component_solutions.push(loop_free_solutions);
                    for (i, j) in component.iter().copied() {
                        grid[(i, j)] = '.';
                    }
                    true
                }
            })
            .collect();
        if num_components == components.len() {
            // No change -- iteration stable
            break;
        }
    }

    println!("Components: {:?}", components.len());
    println!(
        "Will have to check {} combinations.",
        component_solutions
            .iter()
            .map(|c| c.len())
            .product::<usize>()
    );
    // Turns out we only have one valid cycle at this point, so no need for DFS

    println!("Part 2: {}", score(&grid));

    Ok(())
}
