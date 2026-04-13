      subroutine cnqadd (p3,ax,a,bx,b,cx,c)
      double precision p3(0:3)
      double precision ax,a,bx,b,cx,c
      p3(0)=p3(0)+a*b*c
      p3(1)=p3(1)+ax*b*c + a*bx*c + a*b*cx
      p3(2)=p3(2)+a*bx*cx + ax*b*cx + ax*bx*c
      p3(3)=p3(3)+ax*bx*cx
c----------------------------------------------------------------------
c      subroutine draw8(c8)
c      double precision c8(0:3)
c      real c(0:3)
c      integer i,j
c      i=0
c      if(c8(0).eq.-1.) i=3
c      if(c8(0).ge.0.) i=2
c      if(i.eq.0) return
c      do 1 j=0,i
c       c(j)=c8(j)
c1     continue
c      call draw(c)
c      end
c----------------------------------------------------------------------
      end
