      subroutine inqxbt(ptbut,xyc)
      integer ptbut
      real xyc(4)
c     lit la position en cm. du bouton pointe par ptbut :
c     en in:
c       ptbut = pointeur sur bouton
c     en out:
c        xyc  = extremas ( en cm.) du boutons (xmin,xmax,ymin,ymax)
       include 'boutons.ins'
c ======================================================================
      if(ptbut.le.0)return
      xyc(1)=xycm(1,ptbut)
      xyc(2)=xycm(2,ptbut)
      xyc(3)=xycm(3,ptbut)
      xyc(4)=xycm(4,ptbut)
      end  
