use std::collections::HashMap;

fn main() {
    let mut hm:HashMap<i32,i32>=HashMap::new();
    for k in std::fs::read_to_string("../inputs/day01.txt")
             .unwrap().lines().map(|l| l.parse().unwrap()).collect::<Vec<i32>>()
    {
        hm.entry(k).and_modify(|c|*c+=1).or_insert(1);
    }
    let mut a:Vec<(i32,i32)>=hm.into_iter().collect(); a.sort_by_key(|x|x.1);
    assert!(147517440 == a.iter().rev().take(3).map(|x|x.0).product());
    assert!(333520242 == a.iter().take(3).map(|x|x.0).product());
}
