      subroutine ccntc(c,cnt,c2,nb)
      real c(0:5,2),cnt(0:3),c2(0:3)
      integer nb
c
c     c  = cercle de centre cnt et tangent a c2
c     nb = nombre de solutions
c
      include 'emc2_cr8.ins'
c
      real dd
c
      c(0,1)=vide
      c(0,2)=vide
      if(c2(0).eq.vide.or.cnt(0).ne.point)return
      c(1,1)=cnt(1)
      c(2,1)=cnt(2)
      c(1,2)=cnt(1)
      c(2,2)=cnt(2)
      nb=1
      if(c2(0).eq.point)then
        c(0,1)=sqrt((cnt(1)-c2(1))**2+(cnt(2)-c2(2))**2)
      elseif(c2(0).eq.droite)then
        c(0,1)=abs(c2(1)*cnt(1)+c2(2)*cnt(2)+c2(3))
      elseif(c2(0).ge.point)then
        dd=sqrt((cnt(1)-c2(1))**2+(cnt(2)-c2(2))**2)
        if(dd.le.c2(0))then
c         cnt est interieur a c2 (une solution)
          c(0,1)=c2(0)-dd
        else
c         cnt est exterieur a c2 (2 solutions)
          nb=2
          c(0,1)=dd-c2(0)
          c(0,2)=dd+c2(0)
        endif
      endif
      return
      end
