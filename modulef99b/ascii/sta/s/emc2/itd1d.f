      subroutine itd1d(p,d1,d2)
      real p(0:3),d1(0:3),d2(0:3)
c
c     p   =  point d'intersection des deux droites d1 d2 | vide
c
      include 'emc2_cr8.ins'
c
      p(0)=vide
      if(d1(0).eq.vide.or.d2(0).eq.vide)return
      if(d1(0).ne.droite.or.d2(0).ne.droite)then
        print*,'ERREUR:ITD1D, MAUVAIS TYPE',d1(0),d2(0)
        return
      endif
 
      p(2)=d1(2)*d2(1)-d1(1)*d2(2)
      if(p(2).ne.0.)then
        p(0)=point
        p(1)=(d2(2)*d1(3)-d1(2)*d2(3))/p(2)
        p(2)=(d1(1)*d2(3)-d2(1)*d1(3))/p(2)
      endif
      end
