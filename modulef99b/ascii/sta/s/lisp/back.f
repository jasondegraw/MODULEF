c     f_lisp
      subroutine back(pt)
      integer pt
c
c     remet la cellule de liste pointee par pt en free liste
c             (ne modifie pas pt, mais modifie le contenu de la cellule)
c
      include 'cmmlistes.ins'
c
      if(pt.ne.nil)then
        cdr(pt)=free
        free=pt
      endif
      end
