      subroutine topocc(c1,c2,topo)
      real c1(0:3),c2(0:3)
      integer topo
c
c     topo =0 si c1^c2=0   (c1 et c2 exterieurs l'un a l'autre)
c     topo =1 si c1^c2=c1  (c1 dans c2) (jamais si c1 est une droite)
c     topo =2 si c1^c2=c2  (c2 dans c1) (jamais si c2 est une droite)
c     topo =3 si c1^c2#0   (c1 et c2 s'intersectent)
c
      include 'emc2_cr8.ins'
c
      real a,dray,p(0:3)
      integer rayon
      parameter(rayon=0)
      real dtc1c2
      external dtc1c2
c
      if(c1(0).eq.vide.or.c2(0).eq.vide)then
        print*,'TOPOCC ERREUR DE TYPE'
        topo=0
      elseif(c1(0).eq.droite)then
        if(c2(0).eq.droite)then
          call itd1d(p,c1,c2)
          if(p(0).eq.vide)then
            topo=0
          else
            topo=3
          endif
        else
c         c1 une droite et c2 un cercle
          if(dtc1c2(c1,c2).gt.c2(0))then
            if(c1(1)*c2(1)+c1(2)*c2(2)+c1(3).gt.0.)then
c              c2 a l'interieur de c1
               topo=2
            else
               topo=0
            endif
          else
            topo=3
          endif
        endif
      elseif(c2(0).eq.droite)then
        if(dtc1c2(c1,c2).gt.c1(0))then
          if(c2(1)*c1(1)+c2(2)*c1(2)+c2(3).gt.0.)then
            topo=1
          else
            topo=0
          endif
        else
          topo=3
        endif
      else
c       c1 et c2 sont des cercles
        a=sqrt((c1(1)-c2(1))**2+(c1(2)-c2(2))**2)
        dray=abs(c1(rayon)-c2(rayon))
        if(a.gt.(c1(rayon)+c2(rayon)+eps))then
c         non intersection cercles exterieurs l'un a l'autre
          topo=0
        elseif( dray.gt.(a+eps))then
c         non intersection cercles interieurs
          if(c1(rayon).gt.c2(rayon))then
            topo=2
          else
            topo=1
          endif
        elseif(abs(c1(rayon)+c2(rayon)-a).le.eps)then
c         tangence cercles exterieurs
          topo=0
        elseif(abs(dray-a).le.eps)then
c         tangence cercles interieurs
          if(abs(c1(rayon)-c2(rayon)).lt.eps)then
c           cercles concentriques de meme rayon
            topo=1
          elseif(c1(rayon).gt.c2(rayon))then
            topo=2
          else
            topo=1
          endif
        else
c         intersection des cercles
          topo=3
        endif
      endif
      return
      end
