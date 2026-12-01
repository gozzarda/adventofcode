use std::collections::HashMap;
use std::io::{self, BufRead};

const NUM_MOST_COMMON: usize = 3;

fn main() {
    let stdin = io::stdin().lock();

    let ids: Vec<u32> = stdin
        .lines()
        .map(|line| line.unwrap().parse().unwrap())
        .collect();

    let mut id_counts = HashMap::new();
    for id in ids {
        *id_counts.entry(id).or_insert(0) += 1;
    }

    let mut id_counts: Vec<(_, _)> = id_counts.into_iter().collect();

    let (pref, _, _) = id_counts.select_nth_unstable_by(NUM_MOST_COMMON, |l, r| r.1.cmp(&l.1));

    let result: u32 = pref.iter().map(|(k, _)| k).product();

    println!("{}", result);
}
