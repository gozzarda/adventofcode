use std::collections::HashMap;
use std::io::{self, BufRead};
use std::iter;

const RAINBOW_LEN: isize = 6;

fn main() {
    let stdin = io::stdin().lock();

    for line in stdin.lines() {
        let prog = line.unwrap();
        let prog = rearrange_prog(&prog);
        let dist = prog_dist(&prog);
        println!("{}", dist);
    }
}

fn rearrange_prog(prog: &str) -> String {
    let mut counts = HashMap::new();
    for colour in prog.chars() {
        *counts.entry(colour).or_insert(0) += 1;
    }

    let mut result = String::new();
    for colour in "rvbgyo".chars() {
        let count = *counts.get(&colour).unwrap_or(&0);
        result.extend(iter::repeat_n(colour, count));
    }

    result
}

fn prog_dist(prog: &str) -> isize {
    let mut pos: isize = 0;
    for colour in prog.chars() {
        let next_mod = rainbow_index(colour).unwrap();
        let dist = (next_mod - pos).rem_euclid(RAINBOW_LEN);
        let step = match dist {
            0 => RAINBOW_LEN,
            d => d,
        };
        pos += step;
    }
    pos
}

const fn rainbow_index(colour: char) -> Option<isize> {
    match colour {
        'r' => Some(0),
        'o' => Some(1),
        'y' => Some(2),
        'g' => Some(3),
        'b' => Some(4),
        'v' => Some(5),
        _ => None,
    }
}
