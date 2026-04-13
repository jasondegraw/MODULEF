      subroutine drawbd(i)
      integer i
c
c     trace l'element i de bd
c
      include 'emc2_commons.ins'
c
      integer j
 
      j=abs(i)
      call draw(bd(0,j))
      return
      end
