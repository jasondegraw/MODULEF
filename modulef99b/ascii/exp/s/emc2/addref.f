      subroutine addref (k,aw,la,nbs1,nba1,nbt1,nbsd1,nbd3,err)
      integer k(nbs1),la,aw(3,la),nbs1,nba1,nbt1,nbsd1,nbd3,err
      include 'emc2_commons.ins'
      integer t,i,j,r,p3(3),i1,i2,pt,j1,j2,ie,laa
      data p3/2,3,1/
      err =0
      do 110 i=1,nbs1
       k(i)=nul
110   continue
      laa = 0
      do 150 ie=nbt+1,nbt1
       do 140 i=1,3
         j1 = nsea(i,ie)
         j2 = nsea(p3(i),ie)
         i1 = min(j1,j2)
         i2 = max(j1,j2)
         pt = k(i1)
130      continue
         if(pt.eq.nul) then
           laa = laa + 1
           if(laa.gt.la) then
            print *,' fatal ERROR addref: la taille du tableau a (1:'
     +             ,la,') est insuffisant =',2*(nbt1-nbt)+(nbs1-nbs)+10
            err = 4
            return
           endif
           aw(1,laa)=k(i1)
           aw(2,laa)=i2
           aw(3,laa)=nsea(i+3,ie)
           k(i1) = laa
           nsea(i+3,ie) = laa
         else
           if(i2.eq.aw(2,pt)) then
              nsea(i+3,ie) = pt
           else
             pt = aw(1,pt)
             goto 130
           endif
         endif
140    continue
150   continue
      print *,' le nb de trou du maillage lu est = '
     +       ,-(nbt1-nbt)+laa-(nbs1-nbs)+1
     +       ,' si le maillage est connexe'
      do 155 i=1,laa
        aw(1,i)=0
        aw(2,i)=0
155   continue
      do 170 ie=nbt+1,nbt1
       do 160 i=4,6
        j=nsea(i,ie)
        if(aw(1,j).eq.0.and.aw(2,j).eq.0) then
          aw(1,j)= ie
          aw(2,j)= i
        else
          if(aw(1,j).gt.0) then
            if(reft(aw(1,j)).eq.reft(ie).and.aw(3,j).eq.0) then
              aw(1,j)=0
              aw(2,j)=1
            else
              aw(1,j)=-ie
              aw(2,j)= i
            endif
          else
            print *,'il y a des aretes referencees plus de 2 fois'
            err=3
            return
          endif
        endif
160    continue
170   continue
      do 180 i=nbs+1,nbs1
       k(i)=0
       if(refs(i).ne.0) then
         nbd3 = nbd3 +1
         if(nbd3.gt.mxbd) return
         k(i)=nbd3
         bd(0,nbd3)=point
         bd(1,nbd3)=cr(1,i)
         bd(2,nbd3)=cr(2,i)
         nuref(gauche,nbd3) = refs(i)
         nuref(droit,nbd3)  = refs(i)
         fissur(nbd3)=.false.
         refs(i)=nbd3
       endif
180   continue
      do 200 i=1,laa
       if(aw(1,i).ne.0)then
         i1 = nsea( p3(aw(2,i)-3) , abs(aw(1,i)) )
         i2 = nsea(    aw(2,i)-3  , abs(aw(1,i)) )
         if(k(i1).eq.0) then
           nbd3 = nbd3 +1
           if(nbd3.gt.mxbd) return
           k(i1)=nbd3
           bd(0,nbd3)=point
           bd(1,nbd3)=cr(1,i1)
           bd(2,nbd3)=cr(2,i1)
           nuref(gauche,nbd3) = refs(i1)
           nuref(droit,nbd3)  = refs(i1)
           fissur(nbd3)=.false.
           refs(i1)=nbd3
         endif
         if(k(i2).eq.0) then
           nbd3 = nbd3 +1
           if(nbd3.gt.mxbd) return
           k(i2)=nbd3
           bd(0,nbd3)=point
           bd(1,nbd3)=cr(1,i2)
           bd(2,nbd3)=cr(2,i2)
           nuref(gauche,nbd3) = refs(i2)
           nuref(droit,nbd3)  = refs(i2)
           fissur(nbd3)=.false.
           refs(i2)=nbd3
         endif
         nbd3 = nbd3 +1
         if(nbd3.gt.mxbd) return
         bd(0,nbd3)   = segmen
         bd(1,nbd3)   = cr(1,i1)
         bd(2,nbd3)   = cr(2,i1)
         bd(3,nbd3)   = cr(1,i2)
         bd(4,nbd3)   = cr(2,i2)
         nuref(gauche,nbd3)  = aw(3,i)
         nuref(droit,nbd3)   = aw(3,i)
         nuref1(gauche,nbd3) = k(i1)
         nuref1(droit,nbd3)  = k(i1)
         nuref2(gauche,nbd3) = k(i2)
         nuref2(droit,nbd3)  = k(i2)
         adp1(nbd3)=k(i1)
         adp2(nbd3)=k(i2)
         raison(nbd3)=1.
         nbnode(nbd3)=2
         fissur(nbd3)=.false.
         nba1 = nba1 + 1
         if(nba1.gt.nbamx) return
         aretbd(1,nba1) = i1
         aretbd(2,nba1) = i2
         refa(nba1)     = nbd3
       endif
200   continue
      nbsd1 = nbsd
      do 30 t = nbt+1,nbt1
       r = reft(t)
       do 10 i=nbsd+1,nbsd1
        if(r.eq.refsd(i)) then
          goto 15
        endif
10     continue
       nbsd1=nbsd1+1
       i=nbsd1
       if(nbsd1.gt.nbsdmx) return
       strfsd(nbsd1)=1
       refsd(nbsd1)=r
       tetsd(nbsd1)=finsd
       ptorsd(nbsd1)=nbsd1
15     continue
       reft(t) = tetsd(i)
       tetsd(i)= t
30    continue
      end
