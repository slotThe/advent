(let [t {} a {}]
  (each [_ x (ipairs (icollect [l (io.lines "../inputs/day01.txt")] (tonumber l)))]
    (set (. t x) (+ 1 (or (. t x) 0))))
  (each [k _ (pairs t)] (table.insert a k))
  (table.sort a (fn [a b] (< (. t a) (. t b))))
  (let [l (length a)]
    (assert (= 147517440 (accumulate [n 1 _ v (ipairs [(table.unpack a (- l 2) (+ l 1))])] (* n v))))
    (assert (= 333520242 (accumulate [n 1 _ v (ipairs [(table.unpack a 1       3      )])] (* n v))))))
