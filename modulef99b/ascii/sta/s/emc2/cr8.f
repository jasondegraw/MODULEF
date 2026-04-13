      subroutine cr8(c1,c2,r,c,ptg,type,nbsol,alpha,dist)
      real c1(0:3),c2(0:3),r,c(0:5,8),ptg(0:5,3,8),alpha
      real dist
      integer nbsol,type(8)
c
c     retourne dans c les nbsol solutions du cercle  de rayon r
c     tangent a c1 et c2
c     dans ptg les deux points de tangence de la solution(i) avec c1 et
c     dans type(i) numero de la solution
c     si c1=point et c2=droite et r=droite on tourne de alpha /c1
c     si c2=point et c1=droite et r=droite on tourne de alpha /c2
c
      include 'emc2_cr8.ins'
c
      integer i,j,k
      real cc(0:3,4),pp(0:5,2),d(0:3),m(0:3),r1,r2
c
      do 20 i=1,8
       c(0,i)=vide
       ptg(0,1,i)=vide
       ptg(0,2,i)=vide
       type(i)=i
20    continue
      nbsol=0
      if(c1(0).eq.vide.or.c2(0).eq.vide.or.r.eq.vide) return
      if(r.gt.point)then
c       on demande des solutions de type cercle
        call addray (c1,-r,cc(0,1))
        call addray (c1,+r,cc(0,2))
        call addray (c2,-r,cc(0,3))
        call addray (c2,+r,cc(0,4))
c        call draw(cc(0,1))
c        call draw(cc(0,2))
c        call draw(cc(0,3))
c        call draw(cc(0,4))
        call itc1c2  (c(0,1),cc(0,1),cc(0,3))
        call itc1c2  (c(0,3),cc(0,1),cc(0,4))
        call itc1c2  (c(0,5),cc(0,2),cc(0,3))
        call itc1c2  (c(0,7),cc(0,2),cc(0,4))
        do  1 i=1,8
          if(c(0,i).eq.point)then
            c(0,i)=r
            call ptgcc(ptg(0,1,i),c(0,i),c1,0.)
            call ptgcc(ptg(0,2,i),c(0,i),c2,0.)
          endif
1       continue
        nbsol=8
 
      elseif(r.eq.point)then
c       on demande des solutions de type point (intersections c1 c2 )
        call itc1c2(c(0,1),c1(0),c2(0))
        nbsol=2
        do 2 i=0,3
          ptg(i,1,1)=c(i,1)
          ptg(i,2,1)=c(i,1)
          ptg(i,1,2)=c(i,2)
          ptg(i,2,2)=c(i,2)
2       continue
 
      elseif(r.eq.droite)then
c       ici on demande des solutions de type droite
        if(c1(0).eq.droite)then
          if(c2(0).eq.droite)then
             if(c1(1).eq.c2(1).and.c1(2).eq.c2(2).and.c1(3).eq.c2(3))
     +       then
c              c1 et c2 sont identiques, on construit les droites // c1
c              a une distance dist de c1
               c(0,1)=c1(0)
               c(1,1)=c1(1)
               c(2,1)=c1(2)
               c(3,1)=c1(3)+dist
               c(0,2)=c1(0)
               c(1,2)=c1(1)
               c(2,2)=c1(2)
               c(3,2)=c1(3)-dist
             else
c              c1 et c2 sont differentes, (on prend les bissectrices)
               call bsd1d2(c(0,1),c1,c2)
             endif
             nbsol=2
          elseif(c2(0).eq.point)then
c           c1 est une droite et c2 est un point
c               (rend la droite faisant un angle alpha / c1 passant par
            call dp1d1a(c(0,1),c2,c1,alpha)
            nbsol=1
          else
c           c1 est une droite et c2 est un cercle
c             (rend les // a c1 et tangent a c2)
            call dp1d1a(d,c2,c1,pi/2.)
            call itc1c2(pp,d,c2)
            call dp1d1a(c(0,1),pp(0,1),c1,0.)
            call dp1d1a(c(0,2),pp(0,2),c1,0.)
            nbsol=2
            do 9 i=0,3
              ptg(i,2,1)=pp(i,1)
              ptg(i,2,2)=pp(i,2)
9           continue
            call itd1d(ptg(0,1,1),c1,d)
            call itd1d(ptg(0,1,2),c1,d)
          endif
        elseif(c1(0).eq.point)then
          if(c2(0).eq.droite)then
c           c1 est un point et c2 est une droite
c             rend la droite faisant un angle alpha / c2 passant par c1
            call dp1d1a(c(0,1),c1,c2,alpha)
            nbsol=1
          elseif(c2(0).eq.point)then
c           c1 est un point et c2 est un point
c             (rend droite passant par c1 et c2)
            call drp1p2(c(0,1),c1,c2)
            nbsol=1
          else
c           c1 est un point et c2 est un cercle
            m(0)=sqrt((c1(1)-c2(1))**2 + (c1(2)-c2(2))**2)
c           c1 est'il sur c2?
            if(abs(m(0)-c2(0)).lt.eps)then
c             c1 est sur c2, on rend la droite tangente a c2 en c1
              call drp1p2(m,c1,c2)
              call dp1d1a(c(0,1),c1,m,pi/2.)
              nbsol=1
              do 3 i=0,3
                ptg(i,1,1)=c1(i)
                ptg(i,2,1)=c1(i)
3             continue
            else
              m(0)=m(0)/2.
              m(1)=(c1(1)+c2(1))/2.
              m(2)=(c1(2)+c2(2))/2.
              call itc1c2(pp,m,c2)
              call drp1p2(c(0,1),c1,pp(0,1))
              call drp1p2(c(0,2),c1,pp(0,2))
              nbsol=2
              do 4 i=0,3
                ptg(i,1,1)=c1(i)
                ptg(i,1,2)=c1(i)
4             continue
              call ptgcc(ptg(0,2,1),c(0,1),c2,0.)
              call ptgcc(ptg(0,2,2),c(0,2),c2,0.)
            endif
          endif
        elseif(c1(0).gt.point)then
          if(c2(0).eq.droite)then
c           c1 est un cercle et c2 est une droite
c             rend les // a c2 et tangentes a c1
            call dp1d1a(d,c1,c2,pi/2.)
            call itc1c2(pp,d,c1)
            call dp1d1a(c(0,1),pp(0,1),c2,0.)
            call dp1d1a(c(0,2),pp(0,2),c2,0.)
            nbsol=2
            do 8 i=0,3
              ptg(i,1,1)=pp(i,1)
              ptg(i,1,2)=pp(i,2)
8           continue
            call itd1d(ptg(0,2,1),c2,d)
            call itd1d(ptg(0,2,2),c2,d)
          elseif(c2(0).eq.point)then
c           c1 est un cercle et c2 est un point
            m(0)=sqrt((c1(1)-c2(1))**2 + (c1(2)-c2(2))**2)
c           c2 est'il sur c1 ?
            if(abs(m(0)-c1(0)).lt.eps)then
c             c2 est sur c1, on rend la droite tangente a c1 en c2
              call drp1p2(m,c2,c1)
              call dp1d1a(c(0,1),c2,m,pi/2.)
              nbsol=1
              do 5 i=0,3
                ptg(i,1,1)=c2(i)
                ptg(i,2,1)=c2(i)
5             continue
            else
              m(0)=m(0)/2.
              m(1)=(c1(1)+c2(1))/2.
              m(2)=(c1(2)+c2(2))/2.
              call itc1c2(pp,c1,m)
              call drp1p2(c(0,1),c2,pp(0,1))
              call drp1p2(c(0,2),c2,pp(0,2))
              nbsol=2
              do 6 i=0,3
                ptg(i,2,1)=c2(i)
                ptg(i,2,2)=c2(i)
6             continue
              call ptgcc(ptg(0,1,1),c(0,1),c1,0.)
              call ptgcc(ptg(0,1,2),c(0,2),c1,0.)
            endif
          else
c           c1 est un cercle et c2 est un cercle
            m(0)=sqrt((c1(1)-c2(1))**2 + (c1(2)-c2(2))**2)/2.
            m(1)=(c1(1)+c2(1))/2.
            m(2)=(c1(2)+c2(2))/2.
            r1=c1(0)
            r2=c2(0)
c           on construit les solution croisees ( 3 et 4)
            call addray(c1,c2(0),cc)
            call itc1c2(pp,cc,m)
            if(pp(0,1).eq.vide) then
              nbsol=2
            else
              call drp1p2(c(0,3),pp(0,1),c2)
              call drp1p2(c(0,4),pp(0,2),c2)
              c(3,3)=c(3,3)-r2
              c(3,4)=c(3,4)+r2
              nbsol=4
            endif
            if(r1.gt.r2)then
              call addray(c1,-r2,cc)
              call itc1c2(pp,cc,m)
              call drp1p2(c(0,1),pp(0,1),c2)
              call drp1p2(c(0,2),pp(0,2),c2)
              c(3,1)=c(3,1)+r2
              c(3,2)=c(3,2)-r2
            elseif(r1.eq.r2)then
              call drp1p2(c(0,1),c1,c2)
              call drp1p2(c(0,2),c1,c2)
              c(3,1)=c(3,1)+r2
              c(3,2)=c(3,2)-r2
            else
c             r1 < r2
              call addray(c2,-r1,cc)
              call itc1c2(pp,m,cc)
              call drp1p2(c(0,1),c1,pp(0,1))
              call drp1p2(c(0,2),c1,pp(0,2))
              c(3,1)=c(3,1)+r1
              c(3,2)=c(3,2)-r1
            endif
            do 7 i=1,nbsol
              call ptgcc(ptg(0,1,i),c(0,i),c1,0.)
              call ptgcc(ptg(0,2,i),c(0,i),c2,0.)
7           continue
          endif
        endif
 
      endif
c     tassement des solutions
      j=0
      do 99 i=1,nbsol
       if(c(0,i).ne.vide)then
         j=j+1
         type(j)=type(i)
         do 98 k=0,5
          c(k,j)=c(k,i)
          ptg(k,1,j)=ptg(k,1,i)
          ptg(k,2,j)=ptg(k,2,i)
98       continue
       endif
99    continue
      nbsol=j
      return
      end
