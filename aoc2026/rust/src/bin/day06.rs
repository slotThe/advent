use itertools::{Itertools, iproduct};
use rust_aoc_util::{slurp_nums};
use std::collections::HashMap;

type C = (i32,i32);

fn pls((a,b): C, (c,d): C) -> C { return(a+c,b+d); }

fn to_grid(inp: HashMap<i32,Vec<i32>>) -> HashMap<i32,C> {
    fn go(inp: &HashMap<i32,Vec<i32>>, mut grid: HashMap<i32,C>, mut rgrid: HashMap<C,i32>, a: i32, c: C)
          -> Option<HashMap<i32,C>>
    {
        if grid.values().contains(&c) {return None;}
        let dirs = [(0,-1),(1,0),(0,1),(-1,0)].into_iter();

        // Grid neighbours and input neighbours should be identical.
        let gns:Vec<_> = dirs.clone().filter_map(|d|rgrid.get(&(pls(c,d)))).sorted().collect();
        let ins:Vec<_> = inp[&a].iter().filter(|x|grid.contains_key(x)).sorted().collect();
        if gns!=ins {return None;}

        grid.insert(a,c); rgrid.insert(c,a); if grid.len()==inp.len() {return Some(grid);}

        // Pick element with most neighbours on grid as next target.
        match inp.keys().filter(|x|!grid.contains_key(x))
            .max_by_key(|x|inp[x].iter().filter(|n|grid.contains_key(n)).count())
        {
            None => return Some(grid),
            Some(nxt) => {
                let n = inp[nxt].iter().find(|n2|grid.contains_key(n2)).unwrap(); // Random neighbour of next
                for d in dirs {
                    match go(inp, grid.clone(), rgrid.clone(), *nxt, pls(grid[n],d)) {
                        None => {},
                        Some(gd) => return Some(gd),
                    }
                }
            },
        }
        None
    }
    return go(&inp, HashMap::new(), HashMap::new(), 1, (0,0)).unwrap();
}

fn swappidyswap(grid: HashMap<i32,C>) -> HashMap<i32,C> {
    for (swp,mx,my) in iproduct!([false,true], [-1,1], [-1,1]) {
        let go = |(x,y)| { let(x,y)=if swp{(y,x)}else{(x,y)}; (x*mx+47,y*my+30) };
        if go(grid[&2])==(29,59) && go(grid[&3])==(56,35) {
            return grid.iter().map(|(x,c)|(*x,go(*c))).collect()
        }
    }
    unreachable!()
}

fn main() {
    let inp: Vec<Vec<i32>> = std::fs::read_to_string("../inputs/day06.txt").unwrap()
        .lines().filter_map(|x|slurp_nums(&x.replace("-"," ")).ok()).collect();
    let mut hm: HashMap<i32, Vec<i32>>=HashMap::new();
    for v in inp {
        let x=v[0];
        for &y in &v[1..] {
            hm.entry(x).and_modify(|vx| vx.push(y)).or_insert(vec![y]);
            hm.entry(y).and_modify(|vy| vy.push(x)).or_insert(vec![x]);
        }
    }
    let grid = swappidyswap(to_grid(hm));
    let ((xmn,ymn),(xmx,ymx)) = grid.values().minmax().into_option().unwrap();
    println!("{}", grid.iter().find(|(_,e)| **e==((xmx+xmn)/2,(ymx+ymn)/2)).unwrap().0); // 535
    println!("{},{}", grid[&2026].0, grid[&2026].1); // 41,37
}
