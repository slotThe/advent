fn main() {
    std::fs::read_to_string("../inputs/day01.txt")
        .unwrap()
        .lines()
        .for_each(|l| {
            println!("{:?}", l);
        });
}
