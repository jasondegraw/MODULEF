c     f_lisp
      subroutine get(pt)
      integer pt
c
c     renvoie pt=pointeur sur un element de liste , avec cdr(pt)=nil
c
      include 'cmmlistes.ins'
c
      pt=free
      if(pt.eq.nil)then
        print*,'get: ERREUR:plus de place en liste...'
        call tilt
      else
        free=cdr(pt)
        cdr(pt)=nil
      endif
      end
