      subroutine unfiss(j)
      integer j
c     de_fissure l'element j
 
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer i
 
      i=abs(j)
      call drawad(i,-1)
      nuref (droit,i)=nuref (gauche,i)
      nuref1(droit,i)=nuref1(gauche,i)
      nuref2(droit,i)=nuref2(gauche,i)
      fissur(i)=.false.
c     coherence aux 2 extremites
      call coherx(i,1)
      call coherx(i,2)
      call drawad(i,0)
      return
      end
