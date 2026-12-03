use std::cmp::min;
use std::io::{self, BufRead};

fn main() {
    let stdin = io::stdin().lock();
    let mut lines = stdin.lines().map_while(Result::ok).peekable();

    while lines.peek().is_some() {
        let block: Vec<Vec<char>> = (&mut lines)
            .take_while(|line| !line.is_empty())
            .map(|line| line.chars().collect())
            .collect();
        println!("{}", count_trees(&block));
    }
}

fn count_trees(grid: &[Vec<char>]) -> usize {
    let mut count: usize = 0;
    for (r, row) in grid.iter().enumerate() {
        for (c, v) in row.iter().enumerate() {
            if *v != '#' {
                continue;
            }
            for n in 1..=min(r, c) {
                if grid[r - n][c] == '#' && grid[r][c - n] == '#' && grid[r - n][c - n] == '#' {
                    count += 1;
                }
            }
        }
    }
    count
}
