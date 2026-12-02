#![feature(iter_map_windows)]
use itertools::Itertools;

fn main() {
    let inp: Vec<i32> = std::fs::read_to_string("../inputs/day02.txt").unwrap()
        .chars().filter_map(|c|"roygbv".find(c).and_then(|x|Some(x as i32))).collect();

    let one = [0].iter().chain(inp.iter()).map_windows(|[l,c]|1+(*c-*l-1).rem_euclid(6)).sum();
    assert!(3865==one); println!("{one}");

    let two = 6*inp.len() - 5; // Conditioned on o appearing in input
    assert!(6271==two); println!("{two}");
}
