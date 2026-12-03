inp←>'#'=•FLines"../inputs/day03.txt" ⋄ n←≠inp ⋄ os←/○⥊⟜↕⟜≢inp
Sq←{∧´{𝕊x‿y:∨´⟨x<0,y<0,x≥n,y≥n⟩?0;𝕩⊑inp}¨⟨𝕩+𝕨,𝕩+lw←⟨-1⊑𝕨,⊑𝕨⟩,𝕩+𝕨+lw⟩}
411=  +´∾{(Sq⟜𝕩⋈⟜0)¨1+↕n}¨os
2730= +´∾(↕≠os){i𝕊p:{(1⊑p)>1⊑𝕩?0;(𝕩-p)Sq p}¨i↑os}¨os
