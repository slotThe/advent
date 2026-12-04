use itertools::Itertools;

fn solve(x: &str) -> usize {
    for i in 1..x.len()+1 {
        let v: Vec<Vec<char>> = x.chars().chunks(i).into_iter().map(|c|c.collect()).collect();
        // Transposing and checking in one!
        if (0..v[0].len()).all(|i|v.iter().filter_map(|r|r.get(i)).filter(|c|**c!='?').unique().count()<=1) {
            return v[0].len();
        }
    }
    panic!("solve: No solution found");
}

fn main() {
    let f = std::fs::read_to_string("../inputs/day04.txt").unwrap();
    let one = f.lines().map(solve).sum::<usize>(); assert!(7909==one); println!("{one}");
    let two = solve(&f.lines().join(""))         ; assert!(1989==two); println!("{two}");
}
