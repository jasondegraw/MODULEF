      logical function testpx(p1,c2)
      real p1(0:5),c2(0:5)
c         si c2 est un segment renvoie true si la projection orthogonale
c                              est dans le segment
c         si c2 est un arc     renvoie true si p1 appartient a l'angle d
c         si c2 est une spline renvoie true si la projection orthogonale
c                              est dans la spline
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      external atang2
      real atang2
 
      real ang1,ang2,ang,pp1(0:3),pp2(0:3),ps1,ps2,dd(0:5)
      real p1p2(0:5)
 
      if(p1(0).ne.point)then
        call scrtch('TESTPX:POINT DE MAUVAIS TYPE')
        print*,'TESTPX:POINT DE MAUVAIS TYPE',p1(0)
        testpx=.false.
        call enddev(devic)
        call tilt
        stop 'FATAL ERROR TESTPX 1'
      endif
      if(c2(0).eq.segmen)then
        pp1(0)=point
        pp1(1)=c2(1)
        pp1(2)=c2(2)
        pp2(0)=point
        pp2(1)=c2(3)
        pp2(2)=c2(4)
        call drp1p2(p1p2,pp1,pp2)
        call dp1d1a(dd,p1,p1p2,pi/2.)
        ps1=dd(1)*c2(1)+dd(2)*c2(2)+dd(3)
        ps2=dd(1)*c2(3)+dd(2)*c2(4)+dd(3)
        if(ps1*ps2.le.-eps/(echel**2))then
          testpx=.true.
        else
          testpx=.false.
        endif
      elseif(c2(0).eq.arc)then
        ang1=atang2(p1(2)-c2(2),p1(1)-c2(1))
        ang2=atang2(c2(4)-c2(2),c2(3)-c2(1))
        ang=mod(ang1-ang2+2*pi,2.*pi)
        if(c2(5).lt.-epsilo)then
          ang=ang-2.*pi
          if(ang.ge.c2(5))then
            testpx=.true.
          else
            testpx=.false.
          endif
        else
          if(ang.le.c2(5))then
            testpx=.true.
          else
            testpx=.false.
          endif
        endif
      elseif(c2(0).eq.spline)then
c        call scrtch('testpx: spline: non implemente')
        testpx=.true.
      elseif(c2(0).eq.droite)then
        testpx=.true.
      elseif(c2(0).ge.point)then
        testpx=.true.
      elseif(c2(0).eq.vide)then
        testpx=.true.
      else
        call scrtch('TESTPX: MAUVAIS TYPE')
        print*,'TESTPX: MAUVAIS TYPE',c2(0)
        testpx=.false.
        call enddev(devic)
        call tilt
        stop 'FATAL ERROR TESTPX 2'
      endif
      end
