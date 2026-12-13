use anyhow::Result;
use prse::Parse;
use std::collections::BTreeMap;
use std::fs::read_to_string;

#[derive(Debug, Parse)]
enum Location {
    #[prse = "{key} is at {x},{y}"]
    Explicit { key: String, x: i64, y: i64 },

    #[prse = "{key} is between {left} and {right}"]
    Halfway {
        key: String,
        left: String,
        right: String,
    },

    #[prse = "{key} is {dx},{dy} from {reference}"]
    Offset {
        key: String,
        dx: i64,
        dy: i64,
        reference: String,
    },
}

impl Location {
    pub fn key(&self) -> &str {
        match self {
            Location::Explicit { key, .. } => key,
            Location::Halfway { key, .. } => key,
            Location::Offset { key, .. } => key,
        }
    }
}

fn lookup(
    key: &str,
    locations: &BTreeMap<String, Location>,
    cache: &mut BTreeMap<String, (i64, i64)>,
) -> (i64, i64) {
    match &locations[key] {
        Location::Explicit { key: _, x, y } => (*x, *y),
        Location::Halfway {
            key: _,
            left,
            right,
        } => {
            let (x1, y1) = lookup(left, &locations, cache);
            let (x2, y2) = lookup(right, &locations, cache);
            ((x1 + x2) / 2, (y1 + y2) / 2)
        }
        Location::Offset {
            key: _,
            dx,
            dy,
            reference,
        } => {
            let (x, y) = lookup(&reference, &locations, cache);
            (x + dx, y + dy)
        }
    }
}

pub fn solve(path: &str) -> Result<()> {
    let input = read_to_string(path)?;
    let locations: BTreeMap<String, Location> = input
        .lines()
        .map(|line| {
            let loc = Location::from_str(line).expect("Couldn't parse location.");
            (loc.key().to_owned(), loc)
        })
        .collect();

    let mut coordinates: BTreeMap<String, (i64, i64)> = BTreeMap::new();
    let part1 = lookup("SHOVEL", &locations, &mut coordinates);

    println!("Part 1: {},{}", part1.0, part1.1);

    Ok(())
}
