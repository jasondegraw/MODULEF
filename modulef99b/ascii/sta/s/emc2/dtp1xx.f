      real function dtp1xx(p1,c2)
      real p1(0:3),c2(0:5)
c
c     retourne la distance entre le point p1 et l'element c2
c
c
      include 'emc2_cr8.ins'
c
      external atang2
      real atang2
 
      real p1p2(0:3),pp1(0:3),pp2(0:3),d(0:3),ps1,ps2,r,ang1,ang2,ang
      real dx,dy
 
      if(p1(0).eq.vide.or.c2(0).eq.vide)then
        dtp1xx=0.
      elseif(c2(0).ge.point)then
        dtp1xx=abs(sqrt((p1(1)-c2(1))**2+(p1(2)-c2(2))**2)-c2(0))
      elseif(c2(0).eq.droite)then
        dtp1xx=abs(c2(1)*p1(1)+c2(2)*p1(2)+c2(3))
      elseif(c2(0).eq.segmen)then
        pp1(0)=0.
        pp1(1)=c2(1)
        pp1(2)=c2(2)
        pp2(0)=0.
        pp2(1)=c2(3)
        pp2(2)=c2(4)
        call drp1p2(p1p2,pp1,pp2)
        dtp1xx=abs(p1p2(1)*p1(1)+p1p2(2)*p1(2)+p1p2(3))
        call dp1d1a(d,p1,p1p2,pi/2.)
        ps1=d(1)*c2(1)+d(2)*c2(2)+d(3)
        ps2=d(1)*c2(3)+d(2)*c2(4)+d(3)
        if(ps1*ps2.gt.0.)then
          dtp1xx=min( sqrt((p1(1)-c2(1))**2+(p1(2)-c2(2))**2),
     +                sqrt((p1(1)-c2(3))**2+(p1(2)-c2(4))**2) )
        endif
      elseif(c2(0).eq.arc)then
        r=sqrt((c2(1)-c2(3))**2+(c2(2)-c2(4))**2)
        dx=c2(3)-c2(1)
        dy=c2(4)-c2(2)
        pp2(1)=c2(1)+dx*cos(c2(5))-dy*sin(c2(5))
        pp2(2)=c2(2)+dx*sin(c2(5))+dy*cos(c2(5))
        ang1=atang2(p1(2)-c2(2),p1(1)-c2(1))
        ang2=atang2(c2(4)-c2(2),c2(3)-c2(1))
        ang=mod(ang1-ang2+2*pi,2.*pi)
        if(c2(5).lt.0.)then
          ang=ang-2.*pi
          if(ang.ge.c2(5))then
            dtp1xx=abs(sqrt((p1(1)-c2(1))**2+(p1(2)-c2(2))**2)-r)
          else
            dtp1xx=sqrt(min( (p1(1)- c2(3))**2 + (p1(2)- c2(4))**2 ,
     +                       (p1(1)-pp2(1))**2 + (p1(2)-pp2(2))**2 ) )
          endif
        else
          if(ang.le.c2(5))then
            dtp1xx=abs(sqrt( (p1(1)-c2(1))**2+(p1(2)-c2(2))**2)-r)
          else
            dtp1xx=sqrt(min( (p1(1)- c2(3))**2 + (p1(2)- c2(4))**2 ,
     +                       (p1(1)-pp2(1))**2 + (p1(2)-pp2(2))**2 ) )
          endif
        endif
      endif
      return
      end
