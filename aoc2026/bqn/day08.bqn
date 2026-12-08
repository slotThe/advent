seed‿start‿step ← •ParseFloat⎊⊣∘⊑∘⌽¨ ((⊣-˜¬×+`)' '⊸=)⊸⊔¨ •FLines"../inputs/day08.txt" ⋄ sn←≠seed
Dn←{⌊0.5+√0.25+2×𝕩-sn} # Given n, solve n = sn+k(k-1)/2 for k
Sol←{seed⊏˜ 1-˜ {𝕩≤sn?𝕩; n←Dn𝕩-1 ⋄ k←1-˜𝕩-sn+(n×n-1)÷2 ⋄ 𝕊k-˜n+n-1}¨𝕩+↕step}
"shjgrcqwhjqcshqc"≡ Sol start
"csjhwqgrccjgrcsh"≡ Sol (100000000000000+start)











# Given an index i in the string, the first thing to do is to find out which
# "run" it came from. The n'th step adds n new elements, so it starts at
# number sn+´↕n-1 and goes until sn+´↕n, where on both sides we also have to
# add the length sn of the seed as an offset. This allows us to reverse
# engineer the index: an index i that's added in step n "comes from" any of
# the n numbers after and including index n earlier in the string. So we can
# first compute n to find the right interval, and then compute the offset k of
# i from the start sn+´↕n-1 of the interval. Thus, i is also found at index
# (n+n-1)-k. We then just iterate that until that is inside of the seed.
