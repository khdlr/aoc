use anyhow::Result;
use ndarray::{Array1, Array2};
use ndarray_linalg::LeastSquaresSvd;
use prse::Parse;
use std::collections::{BTreeMap, BTreeSet};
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

pub fn solve(path: &str) -> Result<()> {
    let input = read_to_string(path)?;

    let locations: Vec<Location> = input
        .lines()
        .map(|line| Location::from_str(line).expect("Couldn't parse location."))
        .collect();

    let nodes: BTreeSet<_> = locations
        .iter()
        .flat_map(|loc| match loc {
            Location::Explicit { key, .. } => vec![key],
            Location::Halfway { key, left, right } => vec![key, left, right],
            Location::Offset { key, reference, .. } => vec![key, reference],
        })
        .collect();
    let node2i: BTreeMap<_, _> = nodes
        .iter()
        .enumerate()
        .map(|(i, n)| (n.to_string(), i))
        .collect();

    let mut matrix: Array2<f64> = Array2::zeros([2 * locations.len(), 2 * node2i.len()]);
    let mut target: Array1<f64> = Array1::zeros([2 * locations.len()]);

    for (i, loc) in locations.iter().enumerate() {
        let ix = 2 * i;
        let iy = 2 * i + 1;
        match loc {
            Location::Explicit { key, x, y } => {
                let cx = 2 * node2i[key];
                let cy = 2 * node2i[key] + 1;
                matrix[[ix, cx]] = 1.0;
                target[[ix]] = *x as f64;

                matrix[[iy, cy]] = 1.0;
                target[[iy]] = *y as f64;
            }
            Location::Halfway { key, left, right } => {
                let kx = 2 * node2i[key];
                let ky = 2 * node2i[key] + 1;

                let lx = 2 * node2i[left];
                let ly = 2 * node2i[left] + 1;

                let rx = 2 * node2i[right];
                let ry = 2 * node2i[right] + 1;

                matrix[[ix, kx]] = 2.0;
                matrix[[iy, ky]] = 2.0;

                matrix[[ix, lx]] = -1.0;
                matrix[[iy, ly]] = -1.0;

                matrix[[ix, rx]] = -1.0;
                matrix[[iy, ry]] = -1.0;

                // tgt remains zero
            }
            Location::Offset {
                key,
                dx,
                dy,
                reference,
            } => {
                let kx = 2 * node2i[key];
                let ky = 2 * node2i[key] + 1;

                let rx = 2 * node2i[reference];
                let ry = 2 * node2i[reference] + 1;

                matrix[[ix, kx]] = 1.0;
                matrix[[iy, ky]] = 1.0;

                matrix[[ix, rx]] = -1.0;
                matrix[[iy, ry]] = -1.0;

                target[[ix]] = *dx as f64;
                target[[iy]] = *dy as f64;
            }
        }
    }

    let lstsq = matrix.least_squares(&target)?;
    // println!("{:?}", lstsq);
    let solution = lstsq.solution;

    let i = node2i["SHOVEL"];
    let shovel_x = solution[[2 * i]].round() as i64;
    let shovel_y = solution[[2 * i + 1]].round() as i64;
    println!("Part 1: {shovel_x},{shovel_y}");

    if let Some(i) = node2i.get("X") {
        let x_x = solution[[2 * i]].round() as i64;
        let x_y = solution[[2 * i + 1]].round() as i64;
        println!("Part 2: {x_x},{x_y}");
    }
    Ok(())
}
