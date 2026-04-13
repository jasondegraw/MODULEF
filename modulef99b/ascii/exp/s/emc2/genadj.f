      subroutine genadj(k,xk,ar,lar)
      include 'emc2_commons.ins'
      integer lar,ar(2,lar),nbafss
      integer k(nbs+nbs)
      real xk(nbs+nbs)
      integer laa,i,j,kk,ie,iep,p3(3),i1,i2,j1,j2,pt,ia,iea,l,isd
      data p3/2,3,1/
      freetr = 0
c--begin code ..........
c     compression des triangle sommets et arete et sd
c-------------------------------------------------------------
c     generation des points
      do 10 i=1,nbs
       k(i)= 0
10    continue
      do 20 i=1,nbt
       nsea(4,i)=0
20    continue
c     boucle sur les triangles
      do 40 i=1,nbsd
       if(refsd(i).ne.videsd) then
         if(tetsd(ptorsd(i)).gt.0) then
           ie = tetsd(ptorsd(i))
           isd = ptorsd(i)
           tetsd(ptorsd(i)) = -ie
c          on force la trf des sous domaine d'origne
           trfsd(1,1,isd)=1.d0
           trfsd(2,1,isd)=0.d0
           trfsd(3,1,isd)=0.d0
           trfsd(1,2,isd)=0.d0
           trfsd(2,2,isd)=1.d0
           trfsd(3,2,isd)=0.d0
           trfsd(1,3,isd)=0.d0
           trfsd(2,3,isd)=0.d0
           trfsd(3,3,isd)=1.d0
           strfsd(isd)=1
30         continue
           if(ie.ne.finsd) then
             if(nsea(1,ie).gt.0) then
               nsea(4,ie) = 1
             endif
             iep = ie
             ie  = reft(iep)
             reft(iep) = isd
             goto 30
           endif
         endif
       endif
40    continue
      do 50 i=1,nbsd
        ptorsd(i)= abs(ptorsd(i))
50    continue
c     compression du tableau des elements
c     -----------------------------------
      l = 0
      do 70 i=1,nbt
       if(nsea(4,i).eq.1) then
         l = l + 1
         do 60 j=1,3
          nsea(j,l)=nsea(j,i)
          k(nsea(j,l)) = 1
60       continue
         reft(l)   = reft(i)
         apavue(l) = apavue(i)
       endif
70    continue
      nbt = l
c     compression du tableau de sommets
c     -----------------------------------
c     les sommets reference par le maillage sont numerote en premier
c     de 1 a nbsrft
      l = 0
      do 75 i=1,nbs
       if(k(i).eq.1) then
         l = l + 1
         k(i)=l
         j = nsorig(i)
         if(k(j).eq.0) k(j)=-1
       endif
75    continue
      nbsrft = l
      do 80 i=1,nbs
       if(k(i).eq.-1) then
         l = l + 1
         k(i) = l
       endif
80    continue
c     renumerotation
      call mshrnm (k,k(nbs+1),xk(nbs+1))
      nbs = l
c     compression du tableau des aretes
      l = 0
      do 100 i=1,nba
        if(aretbd(1,i).ne.0.and.aretbd(2,i).ne.0) then
          l = l + 1
          aretbd(1,l)=aretbd(1,i)
          aretbd(2,l)=aretbd(2,i)
          areadj(1,l)=0
          areadj(2,l)=0
          refa(l) = abs(refa(i))
        endif
100   continue
      nba  = l
      if(nba.gt.lar) then
        print *,' fatal ERROR genadj: la taille du tableau a (1:'
     +         ,lar,') est insufissant =',2*nbt+nbs+10
        call enddev(devic)
        call tilt
        stop 'FATAL ERROR GENADJ 1'
      endif
      do 110 i=1,nbs
       k(i)=nul
110   continue
      nbafss = 0
      fissur(0)=.false.
      do 120 i=1,nba
        i1 = min(aretbd(1,i),aretbd(2,i))
        ar(1,i)=k(i1)
        ar(2,i)=max(aretbd(1,i),aretbd(2,i))
        k(i1) = i
        if(fissur(refa(i))) nbafss = nbafss + 1
120   continue
      laa = nba
      do 150 ie=1,nbt
       do 140 i=1,3
         j1 = nsorig(nsea(i,ie))
         j2 = nsorig(nsea(p3(i),ie))
         i1 = min(j1,j2)
         i2 = max(j1,j2)
         pt = k(i1)
130       continue
         if(pt.eq.nul) then
           laa = laa + 1
           if(laa.gt.lar) then
            print *,' fatal ERROR genadj: la taille du tableau a (1:'
     +             ,lar,') est insuffisant =',2*nbt+nbs+10
            call enddev(devic)
            call tilt
            stop 'FATAL ERROR GENADJ 2'
           endif
           ar(1,laa)=k(i1)
           ar(2,laa)=i2
           k(i1) = laa
           nsea(i+3,ie) = laa
         else
           if(i2.eq.ar(2,pt)) then
             nsea(i+3,ie) = pt
           else
             pt = ar(1,pt)
             goto 130
           endif
         endif
140    continue
150   continue
      nbtrou = -nbt+laa+nbafss-nbsrft+1
c     print *,' on a construit le tableau des aretes '
      print *,' le nb de trous du maillage est = ',nbtrou
     +       ,' si le maillage est connexe nbt=',nbt,' ,nbs=',nbs
     +       ,' nb de sommet reference par le maillage=',nbsrft
      nbtria = nbt
      nbquad = 0
      do 170 ie=1,nbt
       do 160 i=4,6
        j=nsea(i,ie)
        if(j.le.nba) then
          nsea(i,ie) = -j
          if(nsorig(nsea(i-3,ie)).eq.aretbd(1,j)) then
            areadj(1,j) = i + 8*ie
          else
            areadj(2,j) = i + 8*ie
          endif
        elseif(ar(1,j).ge.0) then
          nsea(i,ie) = 0
          ar(1,j)=-ie
          ar(2,j)= i
        else
          iea = -ar(1,j)
          ia  =  ar(2,j)
          nsea(i ,ie ) = 8*iea + ia
          nsea(ia,iea) = 8*ie  + i
          if(apavue(ie).eq.i-3) then
             if(apavue(iea).ne.ia-3) then
               print *,'il y a une incoherence dans les quadrangles'
     +              ,ie,iea,' on triangule tout '
               nbtria = nbt
               nbquad = 0
               do 155 kk = 1,nbt
                 apavue(kk) = 0
155            continue            
             else
               nbquad = nbquad + 1
               nbtria = nbtria - 2
             endif
          endif
        endif
160    continue
170   continue
c     compression des sous domaines
c----------------------------------
      do 180 i=1,nbsd
       k(i)=0
180   continue
      do 190 i=1,nbsd
        if(refsd(i).ne.videsd) then
          if(tetsd(ptorsd(i)).ne.0) then
            k(i)=1
            k(ptorsd(i)) = 1
          endif
        endif
190   continue
      l = 0
      do 210 i=1,nbsd
       if(k(i).eq.1) then
         l = l + 1
         k(i) = l
         tetsd(l)  = tetsd(i)
         ptorsd(l) = ptorsd(i)
         refsd(l)  = refsd(i)
         do 200 j=1,3
          do 200 kk=1,3
           trfsd(kk,j,l)=trfsd(kk,j,i)
200      continue
       endif
210   continue
      nbsd = l
      do 220 i=1,nbsd
       ptorsd(i)=k(ptorsd(i))
220   continue
      do 230 i=1,nbt
       reft(i)=k(reft(i))
230   continue
      call vbdmsh
      end
