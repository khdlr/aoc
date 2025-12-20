use std::fs::read_to_string;

use regex::Regex;

#[allow(unused)]
pub fn solve(path: &str) {
    let mut part_sizes = Vec::new();
    let mut current_part_count = 0;
    let re = Regex::new(r"(\d+)x(\d+): ([\d ]+)").unwrap();

    println!("{path}");
    let mut possible = 0;
    for line in read_to_string(path).unwrap().lines() {
        let line = line.trim();

        if line == "" {
            part_sizes.push(current_part_count);
        } else if line.ends_with(':') {
            current_part_count = 0;
        } else if line.starts_with('.') || line.starts_with('#') {
            current_part_count += line.chars().filter(|c| *c == '#').count() as i64;
        } else {
            let Some(m) = re.captures(line) else {
                panic!("No match! {line}");
            };
            let h = m[1].parse::<i64>().expect("Couldn't parse width");
            let w = m[2].parse::<i64>().expect("Couldn't parse width");
            let area = h * w;

            let mut required_pieces = 0;
            for (&size, count) in part_sizes.iter().zip(m[3].split(' ')) {
                let count = count.parse::<i64>().expect("Parse error");
                required_pieces += size * count;
            }

            if required_pieces <= area {
                possible += 1;
            }
        }
    }

    println!("Part 1: {possible}");
    println!("Part 2: {}", 0);
}
