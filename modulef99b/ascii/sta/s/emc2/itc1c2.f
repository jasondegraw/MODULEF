      subroutine itc1c2(p,c1,c2)
      real p(0:5,2),c1(0:3),c2(0:3)
c
c      p = points d'intersections de c1 avec c2
c
      include 'emc2_cr8.ins'
c
      real ds,dh,dp(0:3),dcc(0:3),dx
c
      p(0,1)=vide
      p(0,2)=vide
      if(c1(0).eq.vide.or.c2(0).eq.vide)then
        return
      endif
 
      if(c1(0).eq.droite)then
        if(c2(0).eq.droite)then
c         c1 et c2 sont des droites
          call itd1d(p,c1,c2)
          p(0,2)=p(0,1)
          p(1,2)=p(1,1)
          p(2,2)=p(2,1)
        else
c         c1 est une droite et c2 est un cercle ou un point
          ds=c1(1)*c2(1)+c1(2)*c2(2)+c1(3)
          dh=(c2(0)-ds)*(c2(0)+ds)
          if( c2(0)-abs(ds) .ge. -eps )then
            if(dh.gt. 0.) then
              dh=sqrt(dh)
              if(dh.lt.eps) dh = 0.
            else
              dh = 0.
            endif
            call pjp1d(p(0,1),c2,c1,+dh)
            call pjp1d(p(0,2),c2,c1,-dh)
          endif
        endif
      else
        if(c2(0).eq.droite)then
c         c1 est un cercle ou un point et c2 est une droite
          ds=c2(1)*c1(1)+c2(2)*c1(2)+c2(3)
          dh=(c1(0)-ds)*(c1(0)+ds)
          if( c1(0)-abs(ds) .ge. -eps )then
            if(dh.gt.0.) then
              dh=sqrt(dh)
              if(dh.lt.eps) dh = 0.
            else
              dh = 0.
            endif
            call pjp1d(p(0,1),c1,c2,-dh)
            call pjp1d(p(0,2),c1,c2,+dh)
          endif
        else
c         c1 et c2 sont des cercles ou des points
          ds=sqrt((c1(1)-c2(1))**2+(c1(2)-c2(2))**2)
          if( ds .ge. eps )then
            dh=sqrt((c1(1)-c2(1))**2+(c1(2)-c2(2))**2 + c1(0)**2)
            dx=(dh-c2(0))*(dh+c2(0))/(2.*ds)
            dh=(c1(0)-dx)*(c1(0)+dx)
            if( dh .ge. -eps )then
              if(dh.gt. eps)then
                dh=sqrt(dh)
              else
                dh = 0.
              endif
              call drp1p2(dcc,c1,c2)
              call dp1d1a(dp,c1,dcc,pi/2.)
              dp(3)=dp(3)+dx
              call pjp1d(p(0,1),c2,dp,dh)
              call pjp1d(p(0,2),c2,dp,-dh)
            endif
          endif
        endif
      endif
      return
      end
