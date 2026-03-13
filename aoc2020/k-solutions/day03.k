i:"#"= 0:"../puzzle-input/day3"; c:#*i; r:#i
/!' instead of ! because that means something different…
/type-based overloading is quite confusing, tbh.
r:{+/ (i.)' ((r-1)>*:)((0;c)!'x+)\0 0}' (1 1; 1 3; 1 5; 1 7; 2 1)
(187=r 1) & (4723283400=*/r)
