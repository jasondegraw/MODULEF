      integer function cons(pt1,pt2)
      integer pt1,pt2
c
c     renvoie: cons= pointeur sur un element de liste dont
c     le car est pt1 et le cdr est pt2
c
      include 'cmmlistes.ins'
c
      cons=free
      if(free.eq.nil)then
        print*,'cons: ERREUR:plus de place en liste...'
        call tilt
      else
        free=cdr(cons)
        cdr(cons)=pt2
        car(cons)=pt1
      endif
      end
