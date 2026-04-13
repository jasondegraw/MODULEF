      subroutine mshdrw (c,nu,i6,t,iop)
      integer i6,c(2,*),nu(i6,*),t,i1,i2,i3,iop
      real x,y
      character*3 ch3
      include 'emc2_cr8.ins'
 
      call ligh3 (-1,-1,fond)
c      if(mod(iop,10).eq.9)
c     &   print *,'mshdrw :t=',t,('x,y=',(c(j,nu(k,t)),j=1,2),k=1,3)
      call debfac(0)
      call mov2to(float(c(1,nu(1,t))),float(c(2,nu(1,t))))
      call lin2to(float(c(1,nu(2,t))),float(c(2,nu(2,t))))
      call lin2to(float(c(1,nu(3,t))),float(c(2,nu(3,t))))
      call finfac
      i1=nu(1,t)
      i2=nu(2,t)
      i3=nu(3,t)
      x = (c(1,i1)+c(1,i2)+c(1,i3))/3
      y = (c(2,i1)+c(2,i2)+c(2,i3))/3
      call ligh3 (-1,-1,rouges)
      write (ch3,'(i3)') t
      if(iop.ge.90) call txt2d(ch3,3,x,y)
      call ligh3 (-1,-1,pafond)
      call mov2to(float(c(1,nu(1,t))),float(c(2,nu(1,t))))
      call lin2to(float(c(1,nu(2,t))),float(c(2,nu(2,t))))
      call lin2to(float(c(1,nu(3,t))),float(c(2,nu(3,t))))
      call lin2to(float(c(1,nu(1,t))),float(c(2,nu(1,t))))
c      print *,(nu(i,t),i=1,6)
      if(iop.ge.100) pause
      end
