      subroutine dofiss(j)
      integer j
c     fissure l'element j
 
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer i
 
      i=abs(j)
      call drawad(i,-1)
      fissur(i)=.true.
      call drawad(i,1)
      return
      end
