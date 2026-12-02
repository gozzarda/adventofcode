use std::io::{self, BufRead};

const RAINBOW_LEN: isize = 6;

fn main() {
    let stdin = io::stdin().lock();

    for line in stdin.lines() {
        let prog = line.unwrap();
        let dist = prog_dist(&prog);
        println!("{}", dist);
    }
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
