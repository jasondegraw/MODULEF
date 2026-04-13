      subroutine gmshqq(nb1,nb2,nb3,nb4,x1,y1,x2,y2,x3,y3,x4,y4
     +           ,nssd,opti,decoup,err,f1,f2,f3,f4,w1,w2)
      integer nb1,nb2,nb3,nb4,nssd,err,opti,quadr,decoup
      real x1(nb1),y1(nb1)
      real x2(nb2),y2(nb2)
      real x3(nb3),y3(nb3)
      real x4(nb4),y4(nb4),det,ld2,ld1
      integer nbt0,nbt1,ii(4),idc(3,2,2),ijk,choix,nbpcom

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
      integer i,j,k
      real f1(mxnode),f2(mxnode),f3(mxnode),f4(mxnode)
      integer w1(nbpmx),w2(nbpmx)
      real xx,yy
      integer nbs1
      data idc / 1, 3, 4,   3, 1, 2, 
     +           2, 4, 1,   4, 2, 3/
 
      if (decoup.eq.quadra) then
        quadr  = 1
      else
        quadr  = 0
      endif
cc      print *,' decoup = ',decoup,' option = ',opti
cc      print *,' nbs = ',nbs,nb1,nb2,nb3,nb4,
      nbs1 = nbs
      if(nbs+nb1*nb2.gt.nbpmx) then
            call scrtch('ERREUR gmshqq ('//
     +      ' genere mesh quadrangle): trop de point a gener')
            return  
      endif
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
 
      do 100 i=1,nb1
        ff1(1)=x1(i)
        ff1(2)=y1(i)
        ff3(1)=x3(i)
        ff3(2)=y3(i)
        do 101 j=1,nb2
          xc= ((nb2-j)*f1(i) + (j-1)*f3(i))/(nb2-1)
          yc= ((nb1-i)*f4(j) + (i-1)*f2(j))/(nb1-1)
          ff2(1)=x2(j)
          ff2(2)=y2(j)
          ff4(1)=x4(j)
          ff4(2)=y4(j)

c                  VERSION TRANSFINIE CLASSIQUE
          xx=(1.-yc)*ff1(1) + xc*ff2(1) + yc*ff3(1) + (1-xc)*ff4(1)
     +    -( (1-xc)*(1-yc)*x4(1) + xc*(1-yc)*x1(nb1)
     +             + xc*yc*x2(nb2) + (1-xc)*yc*x3(1)  )
          yy=(1.-yc)*ff1(2) + xc*ff2(2) + yc*ff3(2) + (1-xc)*ff4(2)
     +    -( (1-xc)*(1-yc)*y4(1) + xc*(1-yc)*y1(nb1)
     +             + xc*yc*y2(nb2) + (1-xc)*yc*y3(1)  )
ccc                   VERSION ALGEBRIQUE PURE
ccc         if(yc.eq.0)then
ccc            alpha1=1
ccc         else
ccc            alpha1=xc*(1-xc)*(1-yc)/((1-xc+yc)*(xc+yc))
ccc         endif
ccc         if(xc.eq.1)then
ccc            alpha2=1
ccc         else
ccc            alpha2=xc*yc*(1-yc)/((1-xc+yc)*(2-xc-yc))
ccc         endif
ccc         if(yc.eq.1)then
ccc            alpha3=1
ccc         else
ccc            alpha3=xc*yc*(1-xc)/((1+xc-yc)*(2-xc-yc))
ccc         endif
ccc         if(xc.eq.0)then
ccc            alpha4=1
ccc         else
ccc            alpha4=yc*(1-xc)*(1-yc)/((1+xc-yc)*(xc+yc))
ccc         endif
ccc         ss= alpha1+alpha2+alpha3+alpha4 
ccc         if(ss.eq.0) ss=1
ccc
cccc         xx=  alpha1*ff1(1) 
cccc     +           + alpha2*ff2(1)
cccc     +           + alpha3*ff3(1) 
cccc     +           + alpha4*ff4(1)
cccc         xx=xx/ss 
cccc
cccc         yy=  alpha1*ff1(2) 
cccc     +      + alpha2*ff2(2)
cccc     +      + alpha3*ff3(2) 
cccc     +      + alpha4*ff4(2)
cccc         yy=yy/ss 
ccccc                   VERSION ALGEBRIQUE CORRIGEE
ccc         beta1=(alpha1+alpha3)*(1-yc)
ccc         beta2=(alpha2+alpha4)*xc
ccc         beta3=(alpha1+alpha3)*yc
ccc         beta4=(alpha2+alpha4)*(1-xc)
ccc         xx=  beta1*ff1(1) 
ccc     +      + beta2*ff2(1)
ccc     +      + beta3*ff3(1) 
ccc     +      + beta4*ff4(1)
ccc         xx=xx/ss 
ccc
ccc         yy=  beta1*ff1(2) 
ccc     +           + beta2*ff2(2)
ccc     +           + beta3*ff3(2) 
ccc     +           + beta4*ff4(2)
ccc         yy=yy/ss 

          nbs1 = nbs1 + 1
          cr(1,nbs1) = xx
          cr(2,nbs1) = yy
101      continue
100    continue
cc    on recolle les point du maillage --- avec les points existant
c     C'EST UN BUG CAR ON RECOLLE AUSSI LES POINTS FRONTIERE ENTRE EUX
C     IL FAUDRAIT RECOLLER LA FRONTIERE D'UN DOMAINE AVEC LES LES POINTS
C     DU MAILLAGE EN QUADRANGLE DE CE DOMAINE
CCCC      call rcpnts(2,cr(1,1),nbs,cr(1,nbs+1),nbs1-nbs
CCCC     +        ,w1,w1(nbs+1),1./33000.,w2,nbs,nbpcom) ! DANS NOPO DE MODULEF
C     MODIF SALTEL DU 4 AOUT 1998 : ON DIMINUE LA PRECISION
      call rcpnts(2,cr(1,1),nbs,cr(1,nbs+1),nbs1-nbs
     +           ,w1,w1(nbs+1),1.e-6,w2,nbs,nbpcom) ! DANS NOPO DE MODULEF
      j = nbs  
      do 130 i=nbs+1,nbs1
        if(w1(i).gt.nbs.or.w1(i).le.0) then
          j = j + 1
          w1(i)=j
          cr(1,j)=cr(1,i)
          cr(2,j)=cr(2,i)
          refs(j)=0
        endif
130   continue
      if(nbs1-j.ne.nb1+nb2+nb3+nb4-4) then
        call scrtch('++ le nb de points recolles <> '//
     +              '  du nb points frontieres ')
        print *,'  nb de points recolles = ',nbs1-j
        print *,'  nb points frontieres  =',nb1+nb2+nb3+nb4-4
        err = -101
      endif
c--------------------------
      nbs1 = j
      nbt0 = 0 
      nbt1 = 0
      k = nbs
      do 210 i= 1, nb1 -1 
      do 200 j= 1, nb2 -1 
       k = k + 1
       ii(1) = w1(k           )
       ii(2) = w1(k + 1       )
       ii(4) = w1(k + nb2     )
       ii(3) = w1(k + nb2 + 1 )
       if(opti.eq.1) then
         choix = 1
       elseif(opti.eq.2) then
         choix = 2
       else
c    ----    on decoupe avec la plus courte diagonale  -------
         ld1=(cr(1,ii(1))-cr(1,ii(3)))**2+(cr(2,ii(1))-cr(2,ii(3)))**2
         ld2=(cr(1,ii(2))-cr(1,ii(4)))**2+(cr(2,ii(2))-cr(2,ii(4)))**2
         if(ld2 - ld1 .lt. -(ld2+ld1) / 100.) then
           choix = 2
         else
           choix = 1
         endif
       endif
       do 190 ijk = 1, 2
         nbt = nbt + 1
         nsea(1,nbt) = ii(idc(1,ijk,choix))
         nsea(2,nbt) = ii(idc(2,ijk,choix))
         nsea(3,nbt) = ii(idc(3,ijk,choix))
         apavue(nbt) = quadr
         det =   (cr(1,nsea(2,nbt))-cr(1,nsea(1,nbt)))
     +          *(cr(2,nsea(3,nbt))-cr(2,nsea(1,nbt)))
     +        -  (cr(2,nsea(2,nbt))-cr(2,nsea(1,nbt)))
     +          *(cr(1,nsea(3,nbt))-cr(1,nsea(1,nbt)))
         if(det.lt.0) then
           nsea(1,nbt) = ii(idc(2,ijk,choix))
           nsea(2,nbt) = ii(idc(1,ijk,choix))
           nbt0 = nbt0 + 1
         else 
           nbt1 = nbt1 + 1
         endif
         reft(nbt) = nssd
190    continue
200   continue
      k = k + 1
210   continue
      nbs = nbs1
      if(nbt1*nbt0.ne.0) then
         print*,' nb de triangles positif =', nbt1 
         print*,' nb de triangles negatif =', nbt0 
         err = -100
         call scrtch(' ERREUR maillage quadrangle element < 0 ')
      endif
      end
