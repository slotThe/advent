i:({(`$x)!y}/ + ":"\' ,/ " "\' "\n"\)' "\n\n"\ 1:"../puzzle-input/day4"
In:{((x=*|y)|x<*|y)&((x=*y)|x>*y)} / x ∈ [y₁, y₂]? k has no ≤ or ≥ by default 🙃
Ap:{(z x y)&(~&/^x y)}; Aps:{&/{Ap[x;*y;*|y]}[x]'y}
Test:{Aps[x;((`byr; {In[.x; 1920 2002]})
             (`iyr; {In[.x; 2010 2020]})
             (`eyr; {In[.x; 2020 2030]})
             (`hgt; {:["cm"~-2#x;In[.-2_x;150 193]; "in"~-2#x;In[.-2_x;59 76]; 0]})
             (`hcl; {(7=#x) & (0=#(1_x)^("a"+!6),("0"+!10)) & ("#"=*x)})
             (`ecl; (~^("amb";"blu";"brn";"gry";"grn";"hzl";"oth")?))    / x ∊ …
             (`pid; {(9=#x) & (0=#x^("0"+!10))}))]}

(156= +/Test'i@&vs) & (230= +/ vs:(0= #`byr`iyr`eyr`hgt`hcl`ecl`pid^ !:)'i)
