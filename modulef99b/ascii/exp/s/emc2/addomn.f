      subroutine addomn(ptdomn)
      integer ptdomn
c
c     ptdomn=pointeur sur nouveau domaine cree
c     elle cree les listes initiales d'un domaine
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      sdomn=cons(cons(cons(cons(nil,nil),nil),nil),sdomn)
      ptdomn=sdomn
c     liste pour decoupage en triangles ou en quadrangles
c     initialement: nil     ,nil     , triangles ,oui    ,oui
c                   ^         ^                   ^        ^
c                 @ 1er ,   @ 2iem               coins , regulier
c                 element   element
      cdr(car(car(car(ptdomn))))=
     +    cons(triang,cons(nil,cons(nil,cons(oui,cons(oui,nil)))))
      return
      end
