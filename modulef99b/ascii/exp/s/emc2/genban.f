      subroutine genban(nb1,nb2,nb3,nb4,x1,y1,x2,y2,x3,y3,x4,y4
     +           ,nssd,opti,decoup,err,f1,f2,f3,f4,w1,w2)
      integer nb1,nb2,nb3,nb4,nssd,err,opti,quadr,decoup
      real x1(nb1),y1(nb1)
      real x2(nb2),y2(nb2)
      real x3(nb3),y3(nb3)
      real x4(nb4),y4(nb4)
      integer nbt1,idc(3,2,2),nbpcom
cc      character*1 cc

c       1-------------------------->nb1 
c      
c   1   * * * * * * * * * * * * * * *  1
c   |   |                           |  |
c   |   *---------------------------*  |
c   |   |                           |  |
c   |   *---------------------------*  |
c   |   |                           |  |
c   |   *---------------------------*  |
c   v   |                           |  v
c nb4   *   *    *    *    *   *    *  nb2
c
c       1-------------------------->nb3
c
c maillage par bandes   d'un quadrangle avec les lignes interieures
c on a  nb2=nb4, mais on peut avoir nb1#nb3
c
      include 'emc2_commons.ins'
      integer nnu(3,nbtmxx)
      equivalence (nnu,nsea)
      include 'ext_flisp.ins'
c 
      parameter (nech = 2000, nbpmax = 500)
cccc      parameter (nbpmx =100, mxnode =100)
c
      real l1,l2,l3,l4,w,ff1(2),ff2(2),ff3(2),ff4(2),xc,yc
      integer i,j,k
      real f1(mxnode),f2(mxnode),f3(mxnode),f4(mxnode)
      integer w1(nbpmx),w2(nbpmx)
      real xx,yy
      integer nbs1
c
c parametres
c------------
      real fx1(nech),fx3(nech), xx1(nech),yy1(nech),xx3(nech),
     &     yy3(nech),xech(nech),yech(nech)
      real xlig3(nbpmax),ylig3(nbpmax)
      real xl1,xl3,alpha,beta,gamma,z1,z3, zz1,zz3,xint,rais,xxl
      integer nblig1,nblig3,ijj,iji
      integer na
      data idc / 1, 3, 4,   3, 1, 2, 
     +           2, 4, 1,   4, 2, 3/
      beta =1.
      gamma = 1.
c on suppose que sur l1 et l3 la raison est constante
      ra1 = sqrt((x1(3)-x1(2))**2+(y1(3)-y1(2))**2)  /
     &      sqrt((x1(2)-x1(1))**2+(y1(2)-y1(1))**2) 
      ra3 = sqrt((x3(3)-x3(2))**2+(y3(3)-y3(2))**2)  /
     &      sqrt((x3(2)-x3(1))**2+(y3(2)-y3(1))**2) 
c--------------------------------------------------------
      if(nb2.ne.nb4) then
        err=-900
        call scrtch('discretisation de 4 contours invalide')
        print *,' bug ',nb1,nb2,nb3,nb4
      endif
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
c------------------------------------------------------------------
c nouvel echantillonage des courbes L1 et L3  (nech) et distribution
c des points dans [xx1(nech), yy1(nech)] et  [xx3(nech), yy3(nech)]
c
      xx1(1) = x1(1)
      yy1(1) = y1(1)
      xx3(1) = x3(1)
      yy3(1) = y3(1)
      el1    = l1/(nech-1)
      el3    = l3/(nech-1)
      xl1    = 0.
      xl3    = 0.
      fx1(1) = 0. 
      fx3(1) = 0. 
      do 1000 i =2, nech
        xl1 = xl1 + el1
        xl3 = xl3 + el3
        fx1(i) = xl1/l1
        fx3(i) = xl3/l3
        do 1001 j =2, nb1
          if(fx1(i).le. f1(j) ) then
            alpha = ( fx1(i) -f1(j-1) ) /( f1(j) -f1(j-1) )
            xx1(i) = alpha*x1(j) + (1.-alpha)* x1(j-1)
            yy1(i) = alpha*y1(j) + (1.-alpha)* y1(j-1)
            goto 1002
          endif
1001    continue
1002  continue
        do 1003 j =2, nb3
          if(fx3(i).le. f3(j) ) then
            alpha = ( fx3(i) -f3(j-1) ) /( f3(j) -f3(j-1) )
            xx3(i) = alpha*x3(j) + (1.-alpha)* x3(j-1)
            yy3(i) = alpha*y3(j) + (1.-alpha)* y3(j-1)
            goto 1004
          endif
1003    continue
1004  continue
1000  continue
      xx1(nech) = x1(nb1) 
      yy1(nech) = y1(nb1) 
      xx3(nech) = x3(nb3) 
      yy3(nech) = y3(nb3) 
c generation des points dans CR(2,.) et des aretes (compteur na) 
c-----------------------------------------------ligne 1
      nblig1 = nb1     
      nbs1 = nbs1 +1 
      cr(1,nbs1) = x1(1)
      cr(2,nbs1) = y1(1)
c      print *,'cr',nbs1,  cr(1,nbs1),cr(2,nbs1)   , 1        
      na = nba
      do 99 k =1, nblig1 -1
         nbs1 = nbs1 + 1
         na = na +1
         aretbd (1,na) = nbs1-1
         aretbd (2,na) = nbs1
         cr(1,nbs1)   = x1(k+1)
         cr(2,nbs1)   = y1(k+1)
c         print *,'cr',nbs1,  cr(1,nbs1),cr(2,nbs1), 1           

99    continue
c------------------------------------------------------------
      do 100 j=2,nb2-1
      ff2(1)=x2(j)
      ff2(2)=y2(j)
      ff4(1)=x4(j)
      ff4(2)=y4(j)
      xxl =0.
      do 101 i=1,nech
        ff1(1)=xx1(i)
        ff1(2)=yy1(i)
        ff3(1)=xx3(i)
        ff3(2)=yy3(i)
          xc= ((nb2-j)*fx1(i) + (j-1)*fx3(i))/(nb2-1)
          yc= ((nech-i)*f4(j) + (i-1)*f2(j))/(nech-1)
          xx=(1.-yc)*ff1(1) + xc*ff2(1) + yc*ff3(1) + (1-xc)*ff4(1)
     +    -( (1-xc)*(1-yc)*x4(1) + xc*(1-yc)*x1(nb1)
     +             + xc*yc*x2(nb2) + (1-xc)*yc*x3(1)  )
          yy=(1.-yc)*ff1(2) + xc*ff2(2) + yc*ff3(2) + (1-xc)*ff4(2)
     +    -( (1-xc)*(1-yc)*y4(1) + xc*(1-yc)*y1(nb1)
     +             + xc*yc*y2(nb2) + (1-xc)*yc*y3(1)  )
c
          xech(i)  = xx
          yech(i)  = yy
          if(i.ge.2) then
           xxl=xxl+sqrt((xech(i)-xech(i-1))**2+(yech(i)-yech(i-1))**2)
          endif
101      continue 
c
c Il faut maintenant distribuer les points du maillage sur la ligne J
c decrite par les nech pts [ xech(i), yech(i) ]
          alpha = 0.5* (f4(j) + f2(j) )
          z1 = (1.-alpha)** beta
          z3 = alpha**beta
          nbp = (nb1*z1 + nb3*z3) /( z1+z3)
          zz1 = (1. -alpha)**gamma
          zz3 = alpha**gamma
          rais = (ra1*zz1 + ra3*zz3) /(zz1+zz3)
c on fait la distribution si nbp .GE. 3
c 
         nblig3 = nbp
         xlig3(1) = xech(1)
         ylig3(1) = yech(1)
         xlig3(nbp) = xech(nech)
         ylig3(nbp) = yech(nech)
           if(nbp.gt.2) then
             if(rais.ge.1.001 .or. rais.le.0.999) then
               xint = xxl *(1-rais) /( 1. -rais**(nbp-1) )
             else
               xint = xxl /(nbp-1)
               rais =1.
             endif
c on construit les nbp-2 pts interieurs a l/nech pres
c on a suppose nech >> max(nb1,nb3)
c
           ijj=1
           xxl =0.
           xs = xint
           do 102 iji = 2, nech
           xxl=xxl+sqrt((xech(iji)-xech(iji-1))**2
     +                  +(yech(iji)-yech(iji-1))**2)
             if(xxl.ge.xs) then
                ijj = ijj +1
                xlig3(ijj) = xech(iji)
                ylig3(ijj) = yech(iji)
                xint =  xint*rais
                xs = xs + xint
                if(ijj.eq. (nbp-1) ) goto 103
                goto 102
             endif
102       continue
103    continue
          endif
c----------------------------------------------------------
c on construit les aretes sd (J-1)
       nbs1 = nbs1 + 1
       if(nbs1.gt.nbpmx) then
c         print *,' trop de points generes '
         err=900
         return
       endif
       cr(1,nbs1 ) = xlig3(1) 
       cr(2,nbs1 ) = ylig3(1) 
c       print *,'cr',nbs1,  cr(1,nbs1),cr(2,nbs1)  , j         
c aretbd verticale  et definition sous domaine
       na = na +1
       aretbd (1,na) = nbs1 - nblig1
       aretbd (2,na) = nbs1
c       print *, 'arete =',na,nbs1 - nblig1 ,nbs1,nblig1
       sd(1,nbsd+j-1) = -(na-nba)
       sd(2,nbsd+j-1) = nssd
c       
       do 98 k =1,nblig3-1
         nbs1 = nbs1 + 1
         if(nbs1.gt.nbpmx) then
           print *,' trop de points generes '
           call scrtch(' trop de points generes')
           err=900
           return
         endif
         na = na +1
         aretbd (1,na) = nbs1-1
         aretbd (2,na) = nbs1
         cr(1,nbs1)   = xlig3(k+1)
         cr(2,nbs1)   = ylig3(k+1)
c         print *,'cr',nbs1,  cr(1,nbs1),cr(2,nbs1)   ,j        
98    continue
c autre aretbd verticale 
       na = na +1 
       aretbd (1,na) = nbs1 - nblig3
       aretbd (2,na) = nbs1
c       print *, 'arete =',nbs1 - nblig3 ,nbs1,nblig3
       
c--------------------------------------------
c progression dans les lignes
       nblig1 = nblig3

100    continue
c
c on complete la derniere couche
c--------------------------------
       nbs1 = nbs1 +1
         if(nbs1.gt.nbpmx) then
c           print *,' trop de points generes '
           call scrtch(' trop de points generes')
           err=900
           return
         endif
       cr(1, nbs1) = x3(1)
       cr(2, nbs1) = y3(1)
c       print *,'cr',nbs1,  cr(1,nbs1),cr(2,nbs1)  , nb2-1         


c aretbd verticale  et definition sous domaine
       na = na +1
       aretbd (1,na) = nbs1 - nblig1
       aretbd (2,na) = nbs1
       sd(1,nbsd+nb2-1) = -na+nba
       sd(2,nbsd+nb2-1) = nssd
c       
       do 97 k =1,nb3-1
         nbs1 = nbs1 + 1
         if(nbs1.gt.nbpmx) then
c           print *,' trop de points generes '
           call scrtch(' trop de points generes')           
           err=900
           return
         endif
         na = na +1
         aretbd (1,na) = nbs1-1
         aretbd (2,na) = nbs1
         cr(1,nbs1)   = x3(k+1)
         cr(2,nbs1)   = y3(k+1)
c         print *,'cr',nbs1,  cr(1,nbs1),cr(2,nbs1)  ,nb2-1
97    continue
c autre aretbd verticale 
       na = na +1 
       aretbd (1,na) = nbs1 - nb3
       aretbd (2,na) = nbs1
c
c appel du mailleur mshptg  avec nbs = nbsmx, le tableau aretbd (2.na)
c sd (2,nb2-1),  le nombre de points est nbs1-nbs
c
c       ICI
      print *,'na=', na,nbs1,nbs1
      do i = nba+1,na
       j=aretbd(1,i)
       k=aretbd(2,i)
c       print*,'arete',i-nba,j-nbs,k-nbs,cr(1,j),cr(2,j),cr(1,k),cr(2,k)
c      call mov2to(cr(1,j),cr(2,j))
c       call lin2to(cr(1,k),cr(2,k))
       aretbd(1,i)=j-nbs
       aretbd(2,i)=k-nbs
      enddo

c      call getxyc(xx,yy,cc)
      call mshptg(cr(1,nbs+1),w1,w1(nbpmx+1),nsea(1,nbt+1)
     +           ,nbs1-nbs,nbs1-nbs,w1(3*nbpmx+1)
     +           ,aretbd(1,nba+1),na-nba,sd(1,nbsd+1),nb2-1,reft(nbt+1)
     +           ,nbt1,0.,0.,0,.false.,err)
      if(err.ne.0) then
        print *,' erreur ',err
        call scrtch(' erreur generation  bande ')
        return
      endif
       
c------------------------------------------------------------------
cc    on recolle les point du maillage --- avec les points existant
      call rcpnts(2,cr(1,1),nbs,cr(1,nbs+1),nbs1-nbs
     +           ,w1,w1(nbs+1),1./33000.,w2,nbs,nbpcom)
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


      if(nbs1-j .ne.nb1+nb2+nb3+nb4-4) then
        call scrtch('++ le nb de points recolles <> '//
     +              '  du nb points frontieres ')
        print *,'  nb de points recolles = ',nbs1-j
        print *,'  nb points frontieres  =',nb1+nb2+nb3+nb4-4
        err = -101
        return
      endif
      nbt1 = nbt + nbt1
      nbs1 = j
      print *,' nb de triangle ',nbt1,nbs1
      do 140 i=nbt1,nbt+1,-1
         apavue(i)=0
         reft(i) = nssd
         do 140 j=1,3
          nsea(j,i)=w1(nnu(j,nbt*2+(i-nbt))+nbs)
          nsea(j+3,i)=0
140     continue

      err = 0
      nbs = nbs1
      nbt = nbt1
      end
