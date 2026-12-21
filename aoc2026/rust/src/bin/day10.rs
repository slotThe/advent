use std::{cmp::Reverse, collections::{HashMap, VecDeque}};
use itertools::Itertools;
use priority_queue::{PriorityQueue}; // XXX perhaps use BinaryHeap to get rid of this

fn main() {
    let inp: Vec<HashMap<(i64, i64), char>> = std::fs::read_to_string("../inputs/day10.txt")
        .unwrap().split("\n\n")
        .map(|g| g.lines().enumerate()
             .map(|(i, r)|r.chars().enumerate().filter_map(|(j, c)|
                    if c == '#' { None } else { Some(((i as i64, j as i64), c)) }).collect())
             .concat())
        .collect();

    let mut one=1; let mut two=1;
    for grid in &inp {
        let goal = grid.iter().filter(|&(_,c)|*c=='S').map(|(x,_)|*x).sorted().collect_vec();
        let start = grid.iter().filter(|(_,c)|**c=='@').map(|((x,y),_)|(*x,*y)).sorted().collect_vec();

        // part 1 is just a bfs, but we go from the goal to the start because
        // we need the map for part 2.
        let mut q = goal.clone().iter().map(|x|(*x,0)).collect::<VecDeque<_>>();
        let mut dist = HashMap::new();
        while let Some(((x,y), n)) = q.pop_front() {
            if !dist.contains_key(&(x,y)) {
                q.extend([(x+1,y),(x-1,y),(x,y+1),(x,y-1)].into_iter()
                         .filter(|a|grid.contains_key(a)).map(|x|(x,n+1)));
                dist.insert((x,y), n);
            }
        }
        one *= start.iter().map(|x|dist[x]).sum::<i64>();

        // part 2 is A* with a heuristic of maximal distance from the goal.
        let h = |xs: &[(i64,i64)]| xs.iter().map(|c|dist[c]).max().unwrap() as i64;
        let mut q = [(start.clone(), Reverse(h(&start)))].into_iter().collect::<PriorityQueue<_,Reverse<_>>>();
        let mut dist2 = HashMap::new(); for (s,_) in &q { dist2.insert(s.clone(),0); }
        while let Some((c,_)) = q.pop() {
            if goal==c && dist2.contains_key(&goal) { break; }
            let neighs = [(1,0),(-1,0),(0,1),(0,-1)].iter().map(|(dx,dy)|
                  c.clone().into_iter().map(|(x,y)| {
                      let z = (x+dx,y+dy);
                      if grid.contains_key(&z) { z } else { (x,y) }
                  }).collect_vec());
            for neigh in neighs {
                let score = dist2[&c]+1;
                if score < *dist2.get(&neigh).unwrap_or(&i64::MAX) {
                    dist2.insert(neigh.clone(), score);
                    q.push_increase(neigh.clone(), Reverse(score+h(&neigh)));
                }
            }
        }
        two *= dist2[&goal];
    }
    assert_eq!(63951003648,one); println!("{one}");
    assert_eq!(1214024760,two) ; println!("{two}");
}
