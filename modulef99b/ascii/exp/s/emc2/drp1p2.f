      subroutine drp1p2(d,p1,p2)
      real d(0:3),p1(0:3),p2(0:3)
c
c     d= droite passant par les points p1 et p2, orientee de p1 vers p2
c       ou vide
c
      include 'emc2_cr8.ins'
c
      real r
c
      d(0)=vide
      if(p1(0).eq.vide.or.p2(0).eq.vide)return
      if(p1(0).lt.point.or.p2(0).lt.point)then
        print*,'ERREUR:DRP1P2, MAUVAIS TYPE',p1(0),p2(0)
        return
      endif
 
      d(1)=p1(2)-p2(2)
      d(2)=p2(1)-p1(1)
      r=sqrt(d(1)**2+d(2)**2)
      if(r.ne.0.)then
        d(0)=droite
        d(1)=d(1)/r
        d(2)=d(2)/r
        d(3)=-(d(1)*p1(1)+d(2)*p1(2))
      endif
      end
