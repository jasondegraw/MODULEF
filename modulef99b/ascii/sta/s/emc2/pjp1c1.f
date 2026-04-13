      subroutine pjp1c1(pj,p1,c1)
      real pj(0:3,2),p1(0:3),c1(0:3)
c
c     pj = points projection de p1 sur cercle c1
c
      include 'emc2_cr8.ins'
c
      real pp(2),dist
c
      if(c1(0).eq.vide.or.p1(0).eq.vide)return
      if(c1(0).le.point.or.p1(0).lt.point)then
        print*,'ERREUR:PJP1C1, MAUVAIS TYPE',c1(0),p1(0)
        return
      endif
      pp(1)=p1(1)-c1(1)
      pp(2)=p1(2)-c1(2)
      dist=pp(1)**2+pp(2)**2
      if(dist.ne.0.)then
        pp(1)=pp(1)/dist
        pp(2)=pp(2)/dist
      endif
      pj(0,1)=point
      pj(1,1)=c1(1)+pp(1)*c1(0)
      pj(2,1)=c1(2)+pp(2)*c1(0)
      pj(0,2)=point
      pj(1,2)=c1(1)-pp(1)*c1(0)
      pj(2,2)=c1(2)-pp(2)*c1(0)
      return
      end
