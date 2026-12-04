use itertools::Itertools;

fn solve(x: &str) -> usize {
    for n in 1..x.len()+1 {
        if (0..n).all(|i|x[i..].chars().step_by(n).filter(|c|*c!='?').unique().count()<=1) {
            return n;
        }
    }
    unreachable!();
}

fn main() {
    let f = std::fs::read_to_string("../inputs/day04.txt").unwrap();
    let one = f.lines().map(solve).sum::<usize>(); assert!(7909==one); println!("{one}");
    let two = solve(&f.lines().join(""))         ; assert!(1989==two); println!("{two}");
}
