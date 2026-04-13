      subroutine emshdw (c,nu,apavue,i6,t,iop)
c
c routine de trace d un triangle
c-------------------------------
      integer i6,nu(i6,*),t,i,iop,apavue(*),p3(3)
      real x,y,c(2,*),xx(4),yy(4)
      character*3 ch3
      include 'emc2_cr8.ins'

      data p3 /2,3,1/
      do 10 i=1,3
       xx(i)=c(1,nu(i,t))
       yy(i)=c(2,nu(i,t))
10    continue
      call poly2f(xx,yy,3,fond,pafond,2)
      if(apavue(t).ge.1.and.apavue(t).le.3) then
        call ligh3 (-1,-1,fond)
        call mov2to(xx(p3(apavue(t))),yy(p3(apavue(t))))
        call lin2to(xx(   apavue(t) ),yy(   apavue(t) ))
        call ligh3 (-1,-1,pafond)
      endif
      if(iop.ge.90) then
        x = (xx(1)+xx(2)+xx(3))/3
        y = (yy(1)+yy(2)+yy(3))/3
        call ligh3 (-1,-1,rouges)
        write (ch3,'(i3)') t
        call txt2d(ch3,3,x,y)
      endif
      if(iop.ge.100) pause
      end
