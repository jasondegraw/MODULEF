      subroutine aligne(l)
      integer l
c     rend >0 le car de la liste l
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer pt1
c     on rend les adresses de l >0
      pt1=l
1     continue
      if(pt1.ne.nil)then
        car(pt1)=abs(car(pt1))
        pt1=cdr(pt1)
        goto 1
      endif
      return
      end
