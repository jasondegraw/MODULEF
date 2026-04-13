      subroutine cnqcc2 (ff1,ff2,r,eqc)
      real ff1(0:3),ff2(0:3)
      double precision f1(0:3),f2(0:3),r
 
      double precision eqc(6)
c     in :
c      soit hyperbole define par f1 ,f2 ,r si  r < dst(f1,f2)
c      telle de  abs(d(f1,m)-d(f2,m))= r
c      soit une ellipse
c      soit une parabole
c      soit 2 droite
c     out :
c     eqc  est l'equation cartesien de la conique
c     eqc(x,y)=eqc(1)*x*x+eqc(2)*y*y+eqc(3)+eqc(4)*x*y+eqc(5)*x+eqc(6)*y
c
c
      include 'emc2_cr8.ins'
c
      double precision a2,b2,c2,lx(0:2),ly(0:2),c1(6),v,v1,v2,ox,oy
      double precision dp(0:3)
      integer i
      do 5 i=0,3
       f1(i)=ff1(i)
       f2(i)=ff2(i)
5     continue
      do 10 i=1,6
       c1(i)=0.
       eqc(i)=0.
10    continue
      if(f1(0).ge.point.and.f2(0).ge.point) then
        v1 = f2(1)-f1(1)
        v2 = f2(2)-f1(2)
        v  = v1**2 + v2**2
        c2 = v/4.
 
        a2 = r*r/4.
        b2 = c2 - a2
c       print *,' foyer 1,2,rayon,distance des foyers:',f1,f2,r,sqrt(v)
c       print *,' a2,b2,c2 =',a2,a2,b2
 
        if(abs(b2).le.eps**2) then
          c1(6) = 1.
        elseif(abs(a2).le.eps**2) then
          c1(5) = 1.
        else
          c1(1)= 1./a2
          c1(2)=-1./b2
          c1(3)=-1.
        endif
        lx(0) = -(f1(1)+f2(1))/2.
        ly(0) = -(f1(2)+f2(2))/2.
        v = sqrt(v)
        if(v.le.eps) then
          lx(1)=1.
          ly(1)=0.
          lx(2)=0.
          ly(2)=1.
          if(abs(r).le.eps) then
            do 20 i=1,6
             c1(i)=0.
20          continue
          endif
        else
         lx(1) = v1/v
         ly(1) = -v2/v
         lx(2) = -ly(1)
         ly(2) = lx(1)
         ox    = lx(1)*lx(0)+lx(2)*ly(0)
         oy    = ly(1)*lx(0)+ly(2)*ly(0)
         lx(0) = ox
         ly(0) = oy
        endif
c       print *,' c1 = ',c1
c       print *,' lx = ',lx
c       print *,' ly = ',ly
        call cnqsub (c1,lx,ly,eqc)
      elseif(f1(0).eq.droite.and.f2(0).eq.droite) then
c
c       (f1+f2)(f1-f2) = 0
c
        eqc(1) = (f1(1)+f2(1))*(f1(1)-f2(1))
        eqc(2) = (f1(2)+f2(2))*(f1(2)-f2(2))
        eqc(3) = (f1(3)+f2(3))*(f1(3)-f2(3))
        eqc(4) = (f1(1)+f2(1))*(f1(2)-f2(2))+(f1(2)+f2(2))*(f1(1)-f2(1))
        eqc(5) = (f1(1)+f2(1))*(f1(3)-f2(3))+(f1(3)+f2(3))*(f1(1)-f2(1))
        eqc(6) = (f1(2)+f2(2))*(f1(3)-f2(3))+(f1(3)+f2(3))*(f1(2)-f2(2))
 
      elseif(f1(0).eq.droite.and.f2(0).ge.point) then
c       on a une parabole
        dp(1) = -f1(2)
        dp(2) =  f1(1)
        dp(3) = -(dp(1)*f2(1)-dp(2)*f2(2))
        b2 = f1(1)*f2(1)+f1(2)*f2(2)+f1(3) + r
        c2 = -.5*b2
        c1(2)=1
        c1(5)=4.*c2
        lx(1)=f1(1)
        lx(2)=f1(2)
        lx(0)=-c2 -(lx(1)*f2(1) + lx(2)*f2(2))
        ly(1)=-f1(2)
        ly(2)= f1(1)
        ly(0)=    -(ly(1)*f2(1) + ly(2)*f2(2))
 
        call cnqsub(c1,lx,ly,eqc)
      elseif(f1(0).ge.point.and.f2(0).eq.droite) then
c       on a une parabole
        b2 = f1(1)*f2(1)+f1(2)*f2(2)+f2(3) + r
        c2 = -.5*b2
        c1(2)=1
        c1(5)=4.*c2
        lx(1)=f2(1)
        lx(2)=f2(2)
        lx(0)=-c2 -(lx(1)*f1(1) + lx(2)*f1(2))
        ly(1)=-f2(2)
        ly(2)= f2(1)
        ly(0)=    -(ly(1)*f1(1) + ly(2)*f1(2))
        call cnqsub(c1,lx,ly,eqc)
      endif
      end
