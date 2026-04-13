      subroutine pjp1d(pj,p1,d1,delta)
      real pj(0:3),p1(0:3),d1(0:3),delta
c
c     pj = point a une distance delta de la projection de p1 sur d1
c          (delta est signe)
c
      include 'emc2_cr8.ins'
c
      real puis
c
      pj(0)=vide
      if(d1(0).eq.vide.or.p1(0).eq.vide)return
      if(d1(0).ne.droite.or.p1(0).lt.point)then
        print*,'ERREUR:PJP1D, MAUVAIS TYPE',d1(0),p1(0)
        return
      endif
 
      puis=d1(1)*p1(1)+d1(2)*p1(2)+d1(3)
      pj(1)=p1(1)-puis*d1(1)
      pj(2)=p1(2)-puis*d1(2)
      if(delta.ne.0.)then
        pj(1)=pj(1)-delta*d1(2)
        pj(2)=pj(2)+delta*d1(1)
      endif
      pj(0)=point
      end
