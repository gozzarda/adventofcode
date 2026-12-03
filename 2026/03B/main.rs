use std::convert::TryFrom;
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
    let rcs = grid_to_list(grid);
    let mut count: usize = 0;
    for (ra, ca) in rcs.iter() {
        for (rb, cb) in rcs.iter() {
            if (ra, ca) == (rb, cb) {
                continue;
            }
            let (dr, dc) = (rb - ra, cb - ca);
            if dr <= 0 || dc < 0 {
                continue;
            }
            let (rc, cc) = (rb - dc, cb + dr);
            let (rd, cd) = (rc - dr, cc - dc);
            let vc = get_cell(grid, rc, cc);
            let vd = get_cell(grid, rd, cd);
            if vc == Some('#') && vd == Some('#') {
                count += 1;
            }
        }
    }
    count
}

fn grid_to_list(grid: &[Vec<char>]) -> Vec<(isize, isize)> {
    let mut rcs = Vec::new();
    for (r, row) in (0isize..).zip(grid.iter()) {
        for (c, v) in (0isize..).zip(row.iter()) {
            if *v == '#' {
                rcs.push((r, c));
            }
        }
    }
    rcs
}

fn get_cell(grid: &[Vec<char>], r: isize, c: isize) -> Option<char> {
    let r = usize::try_from(r).ok()?;
    let c = usize::try_from(c).ok()?;
    grid.get(r).and_then(|row| row.get(c)).copied()
}
