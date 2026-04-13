      subroutine addray (c,r,cc)
      real c(0:3),r,cc(0:3)
c
c     dans cc on retrouve c plus r
c
      include 'emc2_cr8.ins'
c
      integer i
c
      do 10 i=0,3
10     cc(i)=c(i)
      if(c(0).ge.point) then
        cc(0)=abs(c(0)+r)
      elseif(c(0).eq.droite) then
        cc(3) = c(3) + r*sqrt(c(1)**2+c(2)**2)
      endif
      return
      end
