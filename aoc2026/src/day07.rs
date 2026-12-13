use anyhow::Result;
use fraction::Fraction;
use prse::Parse;
use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Display;
use std::fs::{File, read_to_string};
use std::io::Write;
use std::ops::{Add, Sub};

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

    /*
    pub fn normalize(self) -> Self {
        match self {
            Location::Explicit { .. } => self,
            Location::Halfway { key, left, right } => {}
            Location::Offset {
                key,
                dx,
                dy,
                reference,
            } => todo!(),
        }
    }
    */
}

#[derive(Clone, Debug, Eq, PartialEq, Ord, PartialOrd)]
struct PositionalRelation {
    pub from: String,
    pub to: String,
    pub dx: Fraction,
    pub dy: Fraction,
    pub unknowns: BTreeMap<String, Fraction>,
}

impl PositionalRelation {
    pub fn compose(&self, right: &Self) -> Self {
        assert_eq!(self.to, right.from);
        let mut unknowns = BTreeMap::new();
        for (k, v) in self.unknowns.iter().chain(right.unknowns.iter()) {
            *unknowns.entry(k.to_string()).or_default() += v;
            if unknowns[k] == 0.into() {
                unknowns.remove(k);
            }
        }

        Self {
            from: self.from.clone(),
            to: right.to.clone(),
            dx: self.dx + right.dx,
            dy: self.dy + right.dy,
            unknowns,
        }
    }

    pub fn invert(&self) -> Self {
        Self {
            from: self.to.clone(),
            to: self.from.clone(),
            dx: -self.dx,
            dy: -self.dy,
            unknowns: self
                .unknowns
                .iter()
                .map(|(k, v)| (k.to_string(), -v))
                .collect(),
        }
    }

    pub fn resolve(&mut self, variables: &BTreeMap<String, (Fraction, Fraction)>) {
        let keys = self.unknowns.keys().cloned().collect::<Vec<_>>();
        for k in keys {
            if let Some((ox, oy)) = variables.get(&k) {
                self.dx += ox;
                self.dy += oy;
                self.unknowns.remove(&k);
            }
        }
    }

    pub fn normalize(self) -> Self {
        if self.from > self.to {
            self.invert()
        } else {
            self
        }
    }

    pub fn is_fixed(&self) -> bool {
        self.unknowns.is_empty()
    }
}

impl Add for PositionalRelation {
    type Output = Self;

    fn add(self, rhs: Self) -> Self::Output {
        Self::compose(&self, &rhs)
    }
}

impl Sub for PositionalRelation {
    type Output = Self;

    fn sub(self, rhs: Self) -> Self::Output {
        Self::compose(&self, &rhs.invert())
    }
}

impl Display for PositionalRelation {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        // write!(f, "{} -> {}: ", self.from, self.to)?;

        let mut prev_comp = false;
        if (self.dx != 0.into() || self.dy != 0.into()) || self.unknowns.is_empty() {
            write!(f, "+({}, {})", self.dx, self.dy)?;
            prev_comp = true;
        }

        if !self.unknowns.is_empty() {
            for (k, scl) in &self.unknowns {
                if prev_comp {
                    write!(f, " + ")?;
                }
                write!(f, "{scl}*{k}")?;
                prev_comp = true;
            }
        }

        Ok(())
    }
}

#[derive(Default, Debug)]
struct RelationMatrix {
    pub matrix: BTreeMap<(String, String), BTreeSet<PositionalRelation>>,
    pub unknowns: BTreeMap<String, (Fraction, Fraction)>,
}

impl RelationMatrix {
    pub fn new() -> Self {
        Default::default()
    }

    pub fn insert(&mut self, rel: PositionalRelation) {
        let rel = rel.normalize();
        assert!(rel.from < rel.to);
        self.matrix
            .entry((rel.from.clone(), rel.to.clone()))
            .or_default()
            .insert(rel);
    }

    pub fn derive_unknowns(&mut self) {
        for (_, v) in self.matrix.iter_mut() {
            if v.len() <= 1 {
                continue;
            }

            if let Some(fixed) = v.iter().filter(|c| c.is_fixed()).next() {
                let dx = fixed.dx;
                let dy = fixed.dy;

                *v = std::mem::take(v)
                    .into_iter()
                    .map(|mut other| {
                        if other.unknowns.len() == 1 {
                            let (k, &scl) = other
                                .unknowns
                                .iter()
                                .next()
                                .expect("We just checked len == 1!");
                            self.unknowns.insert(k.clone(), (dx / scl, dy / scl));
                            other.unknowns = Default::default();
                            other.dx += dx * scl;
                            other.dy += dy * scl;
                            other
                        } else {
                            other
                        }
                    })
                    .collect();
            }
        }

        for vs in self.matrix.values_mut() {
            *vs = std::mem::take(vs)
                .into_iter()
                .map(|mut v| {
                    v.resolve(&self.unknowns);
                    v
                })
                .collect()
        }
    }
}

impl Display for RelationMatrix {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        writeln!(f, "Matrix:")?;
        for ((a, b), rels) in &self.matrix {
            write!(f, "{a}->{b}:  ")?;
            let mut prev_rel = false;
            for rel in rels {
                if prev_rel {
                    write!(f, " | ")?
                }
                write!(f, "{rel}")?;
                prev_rel = true;
            }
            writeln!(f, "")?;
        }

        Ok(())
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

    let locations: Vec<Location> = input
        .lines()
        .map(|line| Location::from_str(line).expect("Couldn't parse location."))
        .collect();

    // let mut node_relations: BTreeMap<String, Vec<usize>> = BTreeMap::new();
    let mut relation_matrix = RelationMatrix::new();

    for loc in &locations {
        match loc {
            Location::Explicit { key, x, y } => {
                let rel = PositionalRelation {
                    from: "0".to_string(),
                    to: key.to_owned(),
                    dx: (*x).into(),
                    dy: (*y).into(),
                    unknowns: Default::default(),
                };
                relation_matrix.insert(rel);
            }
            Location::Halfway { key, left, right } => {
                let unknown_name = format!("({key}-{left})");
                let rel1 = PositionalRelation {
                    from: left.to_owned(),
                    to: key.to_owned(),
                    dx: 0.into(),
                    dy: 0.into(),
                    unknowns: BTreeMap::from([(unknown_name.clone(), 1.into())]),
                };
                relation_matrix.insert(rel1);

                let rel2 = PositionalRelation {
                    from: key.to_owned(),
                    to: right.to_owned(),
                    dx: 0.into(),
                    dy: 0.into(),
                    unknowns: BTreeMap::from([(unknown_name, 1.into())]),
                };
                relation_matrix.insert(rel2);
            }
            Location::Offset {
                key,
                dx,
                dy,
                reference,
            } => {
                let rel = PositionalRelation {
                    from: reference.to_string(),
                    to: key.to_owned(),
                    dx: (*dx).into(),
                    dy: (*dy).into(),
                    unknowns: Default::default(),
                };
                relation_matrix.insert(rel);
            }
        }
    }

    // Iterate Floyd Warshall-ish algorithm...
    // let mut changed = true;
    // let nodes: Vec<_> = node_relations.keys().cloned().collect();
    println!("{relation_matrix}");
    relation_matrix.derive_unknowns();
    println!("{relation_matrix}");

    let mut bottom_up: BTreeMap<String, (i64, i64)> = locations
        .iter()
        .filter_map(|loc| match loc {
            Location::Explicit { key, x, y } => Some((key.to_owned(), (*x, *y))),
            _ => None,
        })
        .collect();

    // Get Identical (model as offset == 0) nodes

    let mut inserted = true;
    while inserted {
        inserted = false;
        for loc in &locations {
            match loc {
                Location::Explicit { .. } => {}
                Location::Halfway { key, left, right } => {
                    let m = bottom_up.get(key);
                    let l = bottom_up.get(left);
                    let r = bottom_up.get(right);

                    match (m, l, r) {
                        (Some((mx, my)), Some((lx, ly)), None) => {
                            let dx = mx - lx;
                            let dy = my - ly;
                            bottom_up.insert(right.to_owned(), (mx + dx, my + dy));
                            println!("Inserted {right} from {loc:?}");
                            inserted = true;
                        }
                        (Some((mx, my)), None, Some((rx, ry))) => {
                            let dx = mx - rx;
                            let dy = my - ry;
                            bottom_up.insert(left.to_owned(), (mx + dx, my + dy));
                            println!("Inserted {left} from {loc:?}");
                            inserted = true;
                        }
                        (None, Some((lx, ly)), Some((rx, ry))) => {
                            bottom_up.insert(key.to_owned(), ((lx + rx) / 2, (ly + ry) / 2));
                            println!("Inserted {key} from {loc:?}");
                            inserted = true;
                        }
                        _ => {}
                    }
                }
                Location::Offset {
                    key,
                    dx,
                    dy,
                    reference,
                } => {
                    let k = bottom_up.get(key);
                    let r = bottom_up.get(reference);

                    match (k, r) {
                        (Some((kx, ky)), None) => {
                            bottom_up.insert(reference.to_owned(), (kx - dx, ky - dy));
                            println!("Inserted {reference} from {loc:?}");
                            inserted = true;
                        }
                        (None, Some((rx, ry))) => {
                            bottom_up.insert(key.to_owned(), (rx + dx, ry + dy));
                            println!("Inserted {key} from {loc:?}");
                            inserted = true;
                        }
                        _ => {}
                    }
                }
            }
        }
    }

    let mut file = File::create("day07.dot")?;
    writeln!(file, "digraph test {{")?;
    for loc in &locations {
        match loc {
            Location::Explicit { key, x, y } => {
                writeln!(file, "{key} [label=\"{key}: {x},{y}\"];")?;
            }
            Location::Halfway { key, left, right } => {
                let halfway_key = format!("{key}_{left}_{right}");
                writeln!(file, "{halfway_key} [label=\"{left}>{key}<{right}\"];")?;
                writeln!(file, "{halfway_key} -> {key};")?;
                writeln!(file, "{left} -> {halfway_key};")?;
                writeln!(file, "{right} -> {halfway_key};")?;
            }
            Location::Offset {
                key,
                dx,
                dy,
                reference,
            } => {
                writeln!(file, "{reference} -> {key} [label=\"+({dx},{dy})\"];")?;
            }
        }
    }
    writeln!(file, "}}")?;

    // let mut coordinates: BTreeMap<String, (i64, i64)> = BTreeMap::new();
    // let part1 = lookup("SHOVEL", &locations, &mut coordinates);
    // println!("Part 1 (top down ): {},{}", part1.0, part1.1);
    let part1_bu = bottom_up["SHOVEL"];
    println!("Part 1 (bottom up): {},{}", part1_bu.0, part1_bu.1);

    for wanted in [
        "X", "GWSP", "NGNWH", "NBG", "RTDM", "FDSR", "SHNCNW", "PCSH", "WG",
    ] {
        if bottom_up.contains_key(wanted) {
            let part2 = bottom_up[wanted];
            println!("{wanted}: {},{}", part2.0, part2.1);
        }
    }

    Ok(())
}
