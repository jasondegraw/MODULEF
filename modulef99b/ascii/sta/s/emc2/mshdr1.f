      subroutine mshdr1 (c,nu,i6,t,iop)
c
c routine de trace d un triangle
c-------------------------------
      integer i6,nu(i6,*),t,i,iop
      real x,y,c(2,*),xx(4),yy(4)
      character*3 ch3
      include 'emc2_cr8.ins'
 
      do 10 i=1,3
       xx(i)=c(1,nu(i,t))
       yy(i)=c(2,nu(i,t))
10    continue
      call poly2f(xx,yy,3,fond,pafond,2)
      if(iop.ge.90) then
        x = (xx(1)+xx(2)+xx(3))/3
        y = (yy(1)+yy(2)+yy(3))/3
        call ligh3 (-1,-1,rouges)
        write (ch3,'(i3)') t
        call txt2d(ch3,3,x,y)
      endif
      if(iop.ge.100) pause
      end
