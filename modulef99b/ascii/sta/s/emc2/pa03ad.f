      subroutine pa03ad(aa,r,n)
c  standard fortran 66 (a verified pfort subroutine)
c**************************************************************
c*  purpose....                                               *
c*  to find the roots of the real cubic ......                *
c*          a(4)*x**3+a(3)*x**2+a(2)*x+a(1)                   *
c*                                                            *
c*  argument list....                                         *
c*  aa  is a real array of length 4 which will contain the    *
c*      coefficients a.                                       *
c*  r   is a real array which will have its components        *
c*      set to the roots.if there are three real roots,then   *
c*      r(1).le.r(2).le.r(3). for one real root,r(1) is set   *
c*      to it,r(2) is set to the real part of both complex    *
c*      roots and r(3) is set to the imaginary part which is  *
c*      is positive.the dummy value of 1d+70 is returned for  *
c*      each infinite root.this corresponds to a zero         *
c*      leading coefficient.                                  *
c*  n   is an integer whose value will be set by the routine  *
c*      to the number of real roots.                          *
c**************************************************************
      double precision c1,c5,c3,c0,c4,c23,xinf,a,r,b,aa,ta,tb,tc,
     +  te,tf,x,y,z
      dimension a(3),r(3),b(2),aa(4)
      integer n
      data   c1/1.d0/,c5/.5d0/,c3/3.d0/,c0/0.d0/,c4/4.d0/
      data   c23/0.666666666666666667d0/,xinf/1.d+38/
c
c     is leading coefficient zero,ie infinite root.
      if(aa(4).eq.c0)go to 80
      if(aa(1).eq.c0)go to 70
      a(3)=aa(3)/(c3*aa(4))
      a(2)=aa(2)/(c3*aa(4))
      a(1)=aa(1)/aa(4)
      x=a(2)-a(3)*a(3)
      y=a(1)-a(3)*(x+x+a(2))
      z=y**2+c4*x**3
      if(z.ge.c0)goto100
c
c     there are three real roots.
      n=3
      r(1)=-2.0d0*sqrt(-x)
      y=y/(r(1)*x)
      x=r(1)
      y =atan2(sqrt(c1-y),sqrt(c1+y))*c23
      if(a(3).lt.c0)y=y+2.094395102393195d0
c
c     calculate root which does not involve cancellation
      r(1)=x*dcos(y)-a(3)
c
c     deflate cubic from optimal end.
   10 b(1)=-a(1)/r(1)
      b(2)=(b(1)-c3*a(2))/r(1)
      if(abs(r(1)**3).le.abs(a(1)))b(2)=r(1)+c3*a(3)
   20 x=b(2)*b(2)-c4*b(1)
c
c     is the pair of roots real or complex.
      if(x.lt.c0)goto 60
      r(3)=-sign(c5,b(2))*(sqrt(x)+abs(b(2)))
      r(2)=c0
      if(r(3).ne.c0)r(2)=b(1)/r(3)
      if(r(1).le.r(2))go to 30
      ta=r(2)
      r(2)=r(1)
      r(1)=ta
   30 if(r(2).le.r(3))go to 50
      ta=r(3)
      if(r(1).le.r(3))go to 40
      ta=r(1)
      r(1)=r(3)
   40 r(3)=r(2)
      r(2)=ta
   50 n=3
      return
   60 r(2)=-c5*b(2)
      r(3)=c5*sqrt(-x)
      n=1
      return
   70 r(1)=c0
      b(1)=aa(2)/aa(4)
      b(2)=aa(3)/aa(4)
      go to 20
c
c     the cubic has leading coefficient zero,ie quadratic
   80 r(1)=xinf
      if(aa(3).eq.c0)go to 90
      b(1)=aa(1)/aa(3)
      b(2)=aa(2)/aa(3)
      go to 20
c
c     cubic has first two leading coefficients zero
   90 if(aa(2).ne.c0)r(1)=-aa(1)/aa(2)
      r(2)=xinf
      r(3)=xinf
      n=3
      return
c
c     there is one real root.
  100 n=1
      ta=sqrt(z)
      tb=(abs(y)+ta)*c5
      tc=tb**0.333333333333333333d0
      if(tc.gt.0.0d0)go to 110
      r(1)=-a(3)
      r(2)=-a(3)
      r(3)=-a(3)
      n=3
      return
  110 tc=tc-(tc**3-tb)/(c3*tc*tc)
      te=tc*tc+abs(x)
      tf=c1/((x/tc)**2+te)
      if(x.lt.c0)goto120
      x=te/tc
      z=y*tf
      goto130
  120 x=ta*tf
      z=sign(c1,y)*te/tc
  130 if(z*a(3).lt.c0)goto140
      r(1)=-z-a(3)
      go to 10
  140 r(2)=c5*z-a(3)
      r(3)=c5*sqrt(c3)*abs(x)
      r(1)=-a(1)/(r(2)*r(2)+r(3)*r(3))
      end
