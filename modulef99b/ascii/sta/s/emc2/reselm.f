      subroutine reselm(j)
      integer j
c
c      affect raisoo a l'element j
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer i
      i=abs(j)
      call drawad(i,-1)
      raison(i)=raisoo
      call drawad(i,0)
      return
      end
