use infinitable::Infinitable;
use num_bigint::BigUint;
use prse::Parse;
use std::{collections::BTreeSet, fmt::Display, fs::read_to_string};

use anyhow::Result;

#[derive(Debug, Parse)]
enum Operation {
    #[prse = "acc = acc + {value} {condition}"]
    Add { value: i64, condition: Condition },

    #[prse = "acc = {value} - acc {condition}"]
    Sub { value: i64, condition: Condition },
}

impl Operation {
    fn apply(&self, input: i64) -> i64 {
        match self {
            Operation::Add { value, condition } => {
                if condition.applies(input) {
                    input + value
                } else {
                    input
                }
            }
            Operation::Sub { value, condition } => {
                if condition.applies(input) {
                    value - input
                } else {
                    input
                }
            }
        }
    }

    fn preimage(&self, output: i64) -> Vec<i64> {
        let mut res = Vec::with_capacity(2);
        match self {
            Operation::Add { value, condition } => {
                // Assuming condition(input) = false
                if !condition.applies(output) {
                    res.push(output);
                }

                // Assuming condition(input) = true
                if condition.applies(output - value) {
                    res.push(output - value);
                }
                res
            }
            Operation::Sub { value, condition } => {
                // Assuming condition(input) = false
                if !condition.applies(output) {
                    res.push(output);
                }

                // Assuming condition(input) = true
                if condition.applies(value - output) {
                    res.push(value - output);
                }
                res
            }
        }
    }

    fn apply_interval(&self, interval: Interval) -> Vec<Interval> {
        let res: Vec<_> = match *self {
            Operation::Add { value, condition } => condition
                .split(interval)
                .into_iter()
                .map(|(Interval(a, b), do_apply)| {
                    if do_apply {
                        let value: Infinitable<i64> = value.into();
                        Interval(a + value, b + value)
                    } else {
                        Interval(a, b)
                    }
                })
                .collect(),
            Operation::Sub { value, condition } => condition
                .split(interval)
                .into_iter()
                .map(|(Interval(a, b), do_apply)| {
                    if do_apply {
                        let value: Infinitable<i64> = value.into();
                        Interval(value - b, value - a)
                    } else {
                        Interval(a, b)
                    }
                })
                .collect(),
        };

        res
    }
}

impl Display for Operation {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let (op_char, value, cond) = match self {
            Operation::Add { value, condition } => ('+', value, condition),
            Operation::Sub { value, condition } => ('-', value, condition),
        };
        write!(f, "x --> {value} {op_char} x")?;
        match cond {
            Condition::None => {}
            Condition::LT { threshold } => write!(f, " (x < {threshold})")?,
            Condition::GT { threshold } => write!(f, " (x > {threshold})")?,
        }
        Ok(())
    }
}

#[derive(Debug, Parse, Copy, Clone, Eq, PartialEq)]
enum Condition {
    #[prse = ""]
    None,
    #[prse = "if acc < {threshold} "]
    LT { threshold: i64 },
    #[prse = "if acc > {threshold} "]
    GT { threshold: i64 },
}

impl Condition {
    fn applies(&self, value: i64) -> bool {
        match self {
            Condition::None => true,
            Condition::LT { threshold } => value < *threshold,
            Condition::GT { threshold } => value > *threshold,
        }
    }

    fn split(&self, interval: Interval) -> Vec<(Interval, bool)> {
        let Interval(a, b) = interval;

        match *self {
            Condition::None => vec![(interval, true)],
            Condition::LT { threshold } => {
                let threshold = threshold.into();
                // Interval.lower < threshold
                if a < threshold && b >= threshold {
                    vec![
                        (Interval(a, threshold - 1.into()), true),
                        (Interval(threshold, b), false),
                    ]
                } else if a < threshold && b < threshold {
                    vec![(interval, true)]
                } else {
                    vec![(interval, false)]
                }
            }
            Condition::GT { threshold } => {
                let threshold = threshold.into();
                // Interval.lower < threshold
                if a <= threshold && b > threshold {
                    vec![
                        (Interval(a, threshold), false),
                        (Interval(threshold + 1.into(), b), true),
                    ]
                } else if a <= threshold && b <= threshold {
                    vec![(interval, false)]
                } else {
                    vec![(interval, true)]
                }
            }
        }
    }
}

#[derive(Debug, Eq, PartialEq, Ord, PartialOrd, Clone, Copy)]
struct Interval(Infinitable<i64>, Infinitable<i64>);

impl Interval {
    pub fn unrestricted() -> Self {
        Interval(Infinitable::NegativeInfinity, Infinitable::Infinity)
    }

    pub fn empty() -> Self {
        Interval(Infinitable::NegativeInfinity, Infinitable::NegativeInfinity)
    }

    pub fn valid(&self) -> bool {
        self.0 <= self.1 && self.1 != Infinitable::NegativeInfinity
    }
}

impl Display for Interval {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let left = match self.0 {
            Infinitable::Finite(a) => format!("{a}"),
            Infinitable::Infinity => String::from("∞"),
            Infinitable::NegativeInfinity => String::from("-∞"),
        };
        let right = match self.1 {
            Infinitable::Finite(a) => format!("{a}"),
            Infinitable::Infinity => String::from("∞"),
            Infinitable::NegativeInfinity => String::from("-∞"),
        };

        write!(f, "[{left},{right}]")
    }
}

#[derive(Debug, Default)]
struct IntervalCounts {
    counts: BTreeSet<(Interval, BigUint)>,
}

impl IntervalCounts {
    pub fn new() -> Self {
        Default::default()
    }

    pub fn update(&mut self, update: Interval, update_count: BigUint) {
        let old_counts = std::mem::take(&mut self.counts);
        let mut carry = update;

        for (interval, count) in old_counts {
            // println!("Inserting {carry} into {self}, checking {interval}");
            let Interval(a, b) = interval;
            let Interval(c, d) = carry;

            // println!("-------- INSERT OP --------");
            // println!("{self} + {interval}/{carry}");
            if b < c || a > d {
                self.counts.insert((interval, count));
                // println!("simple insert");
            } else {
                // Invariant: current a < a' for all other Intervals yet to come in the iteration
                //
                // Case 1:     a      b
                // interval:   [      ]
                //    carry:       [     ]
                //                 c     d
                //
                // Case 2:             a      b
                // interval:           [      ]
                //    carry:       [     ]
                //                 c     d
                if a < c {
                    // println!("a<c insert: {}", Interval(a, c - 1.into()));
                    self.counts
                        .insert((Interval(a, c - 1.into()), count.clone()));
                } else if c < a {
                    // println!("c<a insert: {}", Interval(c, a - 1.into()));
                    self.counts
                        .insert((Interval(c, a - 1.into()), update_count.clone()));
                } else {
                    // a == c -- Nothing happens
                }

                // println!("inner insert: {}", Interval(a.max(c), b.min(d)));
                self.counts.insert((
                    Interval(a.max(c), b.min(d)),
                    count.clone() + update_count.clone(),
                ));

                if b > d {
                    // println!("b>d insert: {}", Interval(b + 1.into(), d));
                    self.counts.insert((Interval(d + 1.into(), b), count));
                    carry = Interval::empty()
                } else if d > b {
                    carry.0 = b + 1.into();
                    // println!("d>b update: carry={carry}");
                } else {
                    carry = Interval::empty()
                }
            }
            // println!("{self}");
            // println!("-------- END INSERT OP -------\n");
        }
        if carry.valid() {
            self.counts.insert((carry, update_count.clone()));
        }
    }

    pub fn fold(&mut self, op: &Operation) {
        let old_counts = std::mem::take(&mut self.counts);

        for (int, count) in old_counts.iter() {
            for folded in op.apply_interval(*int) {
                self.update(folded, count.clone());
            }
        }
    }
}

impl Display for IntervalCounts {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{{  ")?;
        for (int, count) in &self.counts {
            write!(f, "{int} × {count}  ")?;
        }
        write!(f, "}}")
    }
}

pub fn solve(path: &str) -> Result<()> {
    let input = read_to_string(path)?;
    let ops: Vec<_> = input
        .lines()
        .map(|line| {
            // Parser hack: Append space so that we can pretend
            // that there is always a space after the unconditional
            // ops as well.
            let line = format!("{line} ");
            Operation::from_str(&line).expect("Couldn't parse")
        })
        .collect();

    let mut value = 2026;
    for op in &ops {
        value = op.apply(value);
    }

    // Idea: build "buckets" between thresholds
    // Each thresholded node then folds each bucket either in 1 or 2 other buckets
    let mut interval_counts = IntervalCounts::new();
    interval_counts.update(Interval::unrestricted(), 1.try_into()?);

    for (i, op) in ops.iter().enumerate() {
        interval_counts.fold(op);
        // println!("=== Fold {i} ({op}) ===");
        // println!("{interval_counts}");
    }

    for (interval, count) in interval_counts.counts {
        if interval.0 <= 2026.into() && interval.1 >= 2026.into() {
            println!("{interval}: {count}");
        }
    }

    // let mut values = vec![2026];
    // for (i, op) in ops.iter().rev().enumerate() {
    //     values = values.iter().flat_map(|v| op.preimage(*v)).collect();
    //     println!("{i}/{} : {}", ops.len(), values.len())
    // }
    // println!("Part 2: {}", values.len());

    Ok(())
}
