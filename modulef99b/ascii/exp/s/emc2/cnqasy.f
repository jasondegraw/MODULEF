      subroutine cnqasy(cnq,asymp1,asymp2)
      double precision cnq(6),asymp1(0:3),asymp2(0:3)
      integer x,y,xx,yy,xy,cte
      parameter (xx=1,yy=2,cte=3,xy=4,x=5,y=6)
      integer i
      double precision cnqmx,c(6),long,delta,cc,dd,z1,z2,d,az,bz,cz
      double precision a1,a2,b1,b2,c1,c2,a11,a12,a21,a22,t1,t2,det,eps2
      include 'emc2_cr8.ins'
      eps2 = eps**2
      cnqmx=0.
      do 10 i=1,6
       cnqmx=max(cnqmx,abs(cnq(i)))
10    continue
      asymp1(0)=vide
      asymp2(0)=vide
      if(cnqmx.le.1.e-20) return
      do 20 i=1,6
       c(i)=cnq(i)/cnqmx
20    continue
      if(max(abs(c(xx)),abs(c(xy)),abs(c(yy))).lt.eps**2) then
        long=sqrt(c(x)**2+c(y)**2)
        if(long.gt.eps) then
         asymp1(0) = droite
         asymp1(1) = c(x)  /long
         asymp1(2) = c(y)  /long
         asymp1(3) = c(cte)/long
        endif
        return
      endif
c   si on poser
c      x = a  t  + c
c      y = b  t  + d
c      et l'on fait tendre t -> infini alors on a equation suivante :
c (1)  cxx a a + cxy a b +cyy b b = 0
c      et : a a + b b = 1
      if(abs(c(xx)).gt.abs(c(yy))) then
        if(abs(c(xx)).le.eps2) then
c
c         c(xx) = c(yy) = 0
c
          a1 = 1
          a2 = 0
          b1 = 0
          b2 = 1
        else
c
c         x = t y
c                  2
c         c(xx)   t  + c(xy) t + c(yy) = 0
c
          delta = c(xy)**2 - 4.*c(xx)*c(yy)
          if(delta.ge.-eps2) then
            delta = max(delta,0.d0)
            delta = sqrt(delta)
            t1 = .5*(-c(xy) + delta) / c(xx)
            t2 = .5*(-c(xy) - delta) / c(xx)
            a1 = t1/sqrt(1+t1**2)
            a2 = t2/sqrt(1+t2**2)
            b1 = 1./sqrt(1+t1**2)
            b2 = 1./sqrt(1+t2**2)
          else
            return
          endif
        endif
      else
       if(abs(c(yy)).le.eps2) then
c
c         c(yy) = c(xx) = 0
c
         a1 = 1
         a2 = 0
         b1 = 0
         b2 = 1
       else
c
c        y = t x
c                 2
c        c(yy)   t  + c(xy) t + c(xx) = 0
c
         delta = c(xy)**2 - 4.*c(yy)*c(xx)
         if(delta.ge.-eps2) then
           if(delta.le.eps2) delta = 0.d0
           delta = sqrt(delta)
           t1 = .5*(-c(xy) + delta) / c(yy)
           t2 = .5*(-c(xy) - delta) / c(yy)
           b1 = t1/sqrt(1+t1**2)
           b2 = t2/sqrt(1+t2**2)
           a1 = 1./sqrt(1+t1**2)
           a2 = 1./sqrt(1+t2**2)
         else
           return
         endif
       endif
      endif
c    l'equation :
c  (2)    cxx 2ac + cxy (ad+bc) + cyy 2bd + cx a + cy b
c  (2')   (2a cxx+ b cxy) c + (2b cyy + a cxy) d + cx a+cy b =0
c
      a11 = 2*c(xx)*a1 + c(xy)* b1
      a21 = 2*c(xx)*a2 + c(xy)* b2
      a12 = 2*c(yy)*b1 + c(xy)* a1
      a22 = 2*c(yy)*b2 + c(xy)* a2
      c1  = -(c(x) * a1 + c(y) * b1)
      c2  = -(c(x) * a2 + c(y) * b2)
      det = a11*a22 - a12*a21
      if(abs(det).le.eps2**2) then
c       les doites sont paralleles
c       x = a t - b z
c       y = b t + a z
c       remacque l'equation de la droite est : -b x + a y - z = 0
c       car a a + b b = 1
c       le probleme est trouve z
c       l'equation en z est :
c                    2              2
c  (3)      cxx(at-bz) + cyy (bt+az) + cxy (at-bz)(bt+az)
c
c          +  cx (at-bz) + c2 (bt +az) + cte = 0
c                     2
c       les termes en t   :
c          2       2
c         a cxx + b cyy + ab cxy = 0 d'apres (1)
c
c       les terme en t
c                                    2    2
c         ( -2ab  cxx + 2ab  cyy + (a  - b ) cxy ) z
c       les termes constants
c               2       2              2
c         (cxx b + cyy a  - cxy a b ) z  +(- cx b + cy a) z + cte
c
        d = 2.*a1*b1*(c(yy) -c(xx)) + (a1**2-b1**2)*c(xy)
        if(abs(d).le.eps) then
          az = c(xx) *b1*b1 + c(yy) *a1*a1 -c(xy)*a1*b1
          bz = -c(x)*b1 + c(y)*a1
          cz = c(cte)
          delta = bz**2 - 4.*az*cz
          if(delta.gt.-eps2) then
            delta = max(delta,0.d0)
            delta = sqrt(delta)
            z1 = .5*(-bz + delta)/az
            z2 = .5*(-bz - delta)/az
            asymp1(0) = droite
            asymp2(0) = droite
            asymp1(1) = -b1
            asymp2(1) = -b1
            asymp1(2) =  a1
            asymp2(2) =  a1
            asymp1(3) =  -z1
            asymp2(3) =  -z2
          endif
       endif
      else
        cc =  (c1*a22 - c2*a12) /det
        dd =  (a11*c2 - a21*c1) /det
        asymp1(0) = droite
        asymp2(0) = droite
        asymp1(1) = -b1
        asymp2(1) = -b2
        asymp1(2) =  a1
        asymp2(2) =  a2
        asymp1(3) =  b1*cc - a1*dd
        asymp2(3) =  b2*cc - a2*dd
      endif
      return
      end
