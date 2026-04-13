      subroutine drawq(nb1,nb2,nb3,nb4,x1,y1,x2,y2,x3,y3,x4,y4)
      integer nb1,nb2,nb3,nb4
      real x1(nb1),y1(nb1)
      real x2(nb2),y2(nb2)
      real x3(nb3),y3(nb3)
      real x4(nb4),y4(nb4)
 

c       1------->n1
c    1              1
c    |              |
c    |              |
c    |              |
c    |              |
c    v              v
c    n4 1------->n3 n2
c
c     visualisation d'un quadrangle avec les lignes interieures
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
 
      real l1,l2,l3,l4,w,ff1(2),ff2(2),ff3(2),ff4(2),xc,yc
c      real sigma
      integer i,j,l,lm1
      real f1(mxnode),f2(mxnode),f3(mxnode),f4(mxnode)
      real xx(2,mxnode),yy(2,mxnode)
 
c
c      print*,'drawq:nb1=',nb1,' nb2=',nb2,' nb3=',nb3,' nb4=',nb4
c      print*,'x1=',(x1(i),i=1,nb1)
c      print*,'y1=',(y1(i),i=1,nb1)
c      print*,'x2=',(x2(i),i=2,nb2)
c      print*,'y2=',(y2(i),i=2,nb2)
c      print*,'x3=',(x3(i),i=3,nb3)
c      print*,'y3=',(y3(i),i=3,nb3)
c      print*,'x4=',(x4(i),i=4,nb4)
c      print*,'y4=',(y4(i),i=4,nb4)
      l1=0.
      do 1 i=1,nb1-1
        l1=l1+sqrt((x1(i+1)-x1(i))**2+(y1(i+1)-y1(i))**2)
1     continue
 
      l2=0.
      do 2 i=1,nb2-1
        l2=l2+sqrt((x2(i+1)-x2(i))**2+(y2(i+1)-y2(i))**2)
2     continue
 
      l3=0.
      do 3 i=1,nb3-1
        l3=l3+sqrt((x3(i+1)-x3(i))**2+(y3(i+1)-y3(i))**2)
3     continue
 
      l4=0.
      do 4 i=1,nb4-1
        l4=l4+sqrt((x4(i+1)-x4(i))**2+(y4(i+1)-y4(i))**2)
4     continue
 
      w=0.
      f1(1)=0.
      do 10 i=1,nb1-1
        w=w+sqrt((x1(i+1)-x1(i))**2+(y1(i+1)-y1(i))**2)
        f1(i+1)=w/l1
10     continue
 
      w=0.
      f2(1)=0.
      do 20 i=1,nb2-1
        w=w+sqrt((x2(i+1)-x2(i))**2+(y2(i+1)-y2(i))**2)
        f2(i+1)=w/l2
20     continue
 
      w=0.
      f3(1)=0.
      do 30 i=1,nb3-1
        w=w+sqrt((x3(i+1)-x3(i))**2+(y3(i+1)-y3(i))**2)
        f3(i+1)=w/l3
30     continue
 
      w=0.
      f4(1)=0.
      do 40 i=1,nb4-1
        w=w+sqrt((x4(i+1)-x4(i))**2+(y4(i+1)-y4(i))**2)
        f4(i+1)=w/l4
40     continue
 
      call thick(mince)
      do 100 i=1,nb1
        l=mod(i,2)+1
        lm1=mod(i+1,2)+1
        ff1(1)=x1(i)
        ff1(2)=y1(i)
        ff3(1)=x3(i)
        ff3(2)=y3(i)
        do 101 j=1,nb2
c          xc= ((nb1-i)*f1(i) + (i-1)*f3(i))/(nb1-1)
c          yc= ((nb2-j)*f4(j) + (j-1)*f2(j))/(nb2-1)
          xc= ((nb2-j)*f1(i) + (j-1)*f3(i))/(nb2-1)
          yc= ((nb1-i)*f4(j) + (i-1)*f2(j))/(nb1-1)
          ff2(1)=x2(j)
          ff2(2)=y2(j)
          ff4(1)=x4(j)
          ff4(2)=y4(j)
c          do 102 k=1,nb1-1
c            if(xc.ge.f1(k).and.xc.lt.f1(k+1))then
c              sigma=(xc-f1(k))/(f1(k+1)-f1(k))
c              ff1(1)=x1(k)+(x1(k+1)-x1(k))*sigma
c              ff1(2)=y1(k)+(y1(k+1)-y1(k))*sigma
c            endif
c            if(xc.ge.f3(k).and.xc.lt.f3(k+1))then
c              sigma=(xc-f3(k))/(f3(k+1)-f3(k))
c              ff3(1)=x3(k)+(x3(k+1)-x3(k))*sigma
c              ff3(2)=y3(k)+(y3(k+1)-y3(k))*sigma
c            endif
c102       continue
c          do 103 k=1,nb2-1
c            if(yc.ge.f2(k).and.yc.lt.f2(k+1))then
c              sigma=(yc-f2(k))/(f2(k+1)-f2(k))
c              ff2(1)=x2(k)+(x2(k+1)-x2(k))*sigma
c              ff2(2)=y2(k)+(y2(k+1)-y2(k))*sigma
c            endif
c            if(yc.ge.f4(k).and.yc.lt.f4(k+1))then
c              sigma=(yc-f4(k))/(f4(k+1)-f4(k))
c              ff4(1)=x4(k)+(x4(k+1)-x4(k))*sigma
c              ff4(2)=y4(k)+(y4(k+1)-y4(k))*sigma
c            endif
c103       continue
c                  VERSION TRANSFINIE CLASSIQUE
          xx(l,j)=(1.-yc)*ff1(1) + xc*ff2(1) + yc*ff3(1) + (1-xc)*ff4(1)
     +    -( (1-xc)*(1-yc)*x4(1) + xc*(1-yc)*x1(nb1)
     +             + xc*yc*x2(nb2) + (1-xc)*yc*x3(1)  )
          yy(l,j)=(1.-yc)*ff1(2) + xc*ff2(2) + yc*ff3(2) + (1-xc)*ff4(2)
     +    -( (1-xc)*(1-yc)*y4(1) + xc*(1-yc)*y1(nb1)
     +             + xc*yc*y2(nb2) + (1-xc)*yc*y3(1)  )

calgc                   VERSION ALGEBRIQUE PURE
calg         if(yc.eq.0)then
calg            alpha1=1
calg         else
calg            alpha1=xc*(1-xc)*(1-yc)/((1-xc+yc)*(xc+yc))
calg         endif
calg         if(xc.eq.1)then
calg            alpha2=1
calg         else
calg            alpha2=xc*yc*(1-yc)/((1-xc+yc)*(2-xc-yc))
calg         endif
calg         if(yc.eq.1)then
calg            alpha3=1
calg         else
calg            alpha3=xc*yc*(1-xc)/((1+xc-yc)*(2-xc-yc))
calg         endif
calg         if(xc.eq.0)then
calg            alpha4=1
calg         else
calg            alpha4=yc*(1-xc)*(1-yc)/((1+xc-yc)*(xc+yc))
calg         endif
calg         ss= alpha1+alpha2+alpha3+alpha4 
calg         if(ss.eq.0) ss=1
calg
calg
calg
calg         xx(l,j)=  alpha1*ff1(1) 
calg     +           + alpha2*ff2(1)
calg     +           + alpha3*ff3(1) 
calg     +           + alpha4*ff4(1)
calg         xx(l,j)=xx(l,j)/ss 
calg
calg         yy(l,j)=  alpha1*ff1(2) 
calg     +           + alpha2*ff2(2)
calg     +           + alpha3*ff3(2) 
calg     +           + alpha4*ff4(2)
calg         yy(l,j)=yy(l,j)/ss 
ccorc                   VERSION ALGEBRIQUE CORRIGEE
ccor         beta1=(alpha1+alpha3)*(1-yc)
ccor         beta2=(alpha2+alpha4)*xc
ccor         beta3=(alpha1+alpha3)*yc
ccor         beta4=(alpha2+alpha4)*(1-xc)
ccor         xx(l,j)=  beta1*ff1(1) 
ccor     +           + beta2*ff2(1)
ccor     +           + beta3*ff3(1) 
ccor     +           + beta4*ff4(1)
ccor         xx(l,j)=xx(l,j)/ss 
ccor
ccor         yy(l,j)=  beta1*ff1(2) 
ccor     +           + beta2*ff2(2)
ccor     +           + beta3*ff3(2) 
ccor     +           + beta4*ff4(2)
ccor         yy(l,j)=yy(l,j)/ss 
c
          if(j.gt.1)then
            call mov2to(xx(l,j-1),yy(l,j-1))
            call lin2to(xx(l,j)  ,yy(l,j))
          endif
          if(i.gt.1)then
            call mov2to(xx(l  ,j),yy(l  ,j))
            call lin2to(xx(lm1,j),yy(lm1,j))
          endif
101      continue
100    continue
      return
      end
