      subroutine dp1d1a(d,p1,d1,alpha)
      real d(0:3),p1(0:3),d1(0:3),alpha
c
c     d= droite passant par le point p1 et faisant un angle alpha
c         par rapport a la droite d1
c
      include 'emc2_cr8.ins'
c
      real sinus,cosinu
c
      d(0)=vide
      if(d1(0).eq.vide.or.p1(0).eq.vide)return
      if(d1(0).ne.droite.or.p1(0).lt.point)then
        print*,'ERREUR:DP1D1A, MAUVAIS TYPE',d1(0),p1(0)
        return
      endif
 
      sinus=sin(alpha)
      cosinu=cos(alpha)
      d(0)=droite
      d(1)=d1(1)*cosinu-d1(2)*sinus
      d(2)=d1(1)*sinus +d1(2)*cosinu
      d(3)=-d(1)*p1(1) -d(2)*p1(2)
      end
