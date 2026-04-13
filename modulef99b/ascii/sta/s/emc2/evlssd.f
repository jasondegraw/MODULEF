      subroutine evlssd(isd)
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
      integer i,j,k,isd,ie,iep,ie1,nba1,nbs1,nbt1,nb3,pt,jspl,trii
      integer triii,kkk,kk1,kk2
      integer nbpcom
      integer repavu(0:4)
      data repavu/0,1,3,2,4/
      if(refsd(isd).eq.videsd) return
      if(ptorsd(isd).eq.isd) return
      nba1 = nba
      nbt1 = nbt
      nbs1 = nbs
c      print *,' evlsasd isd=',isd,'nba,nbs,nbt,finbd3 ='
c     &        ,nba,nbs,nbt,finbd3
      do 10 i=0,finbd3
       work(i)=0
10    continue
      trii=mxbd+1
      triii=trii+mxbd+1
      do 20 i=1,nbs+nba
       work(trii+i)=0
20    continue
c
c      copie des triangles du sous domaine et marquage des sommet
c           et des arete du sous domaine
c
      iep = 0
      ie =  tetsd(ptorsd(isd))
25    continue
      if(ie.ne.finsd) then
c        print *,' ie,iep,reft(ie),nbt1',ie,iep,reft(ie),nbt1
        if(nsea(1,ie).eq.0)  then
c         supression des element vide
          ie1 = ie
          if(iep.eq.0) then
            tetsd(isd)=reft(ie)
          else
            reft(iep)=reft(ie)
          endif
          ie=reft(ie)
          reft(ie1) =freetr
          freetr = ie1
        else
          nbt1 = nbt1 + 1
          if(nbt1.le.nbtmx) then
            apavue(nbt1) = apavue(ie)
            do 30 j=1,6
             nsea(j,nbt1)=nsea(j,ie)
30          continue
            do 40 j=1,3
             work(trii+nsea(j,ie)) = 1
             work(trii+nsorig(nsea(j,ie))) = 1
             if(nsea(j+3,ie).lt.0) then
               work(trii+nbs-nsea(j+3,ie))=1
             endif
40          continue
          endif
          iep=ie
          ie=reft(iep)
        endif
        goto 25
      endif
      if(nbt1.gt.nbtmx) then
        call scrtch(' trop d''element genere on de fait rien ')
        return
      endif
      if(nbt.eq.nbt1) then
        print *,'sous domaine vide on le retire',isd
        refsd(isd)=videsd
        return
      endif
c
c     dans tri on a marque si un sommet est reference par le sous domain
c           ansi que les arete les aretes
c     copie  des sommet du sous domaine
c
      do 50 i=1,nbs
       if(work(trii+i).eq.1) then
         nbs1=nbs1+1
         if(nbs1.le.nbpmx) then
           work(trii+i)=nbs1
           cr(1,nbs1) =  trfsd(1,1,isd)*cr(1,i)
     +                 + trfsd(1,2,isd)*cr(2,i)
     +                 + trfsd(1,3,isd)
           cr(2,nbs1) =  trfsd(2,1,isd)*cr(1,i)
     +                 + trfsd(2,2,isd)*cr(2,i)
     +                 + trfsd(2,3,isd)
           refs(nbs1)  =refs(i)
           nsorig(nbs1)=nsorig(i)
           abcurv(nbs1)=abcurv(i)
         endif
       endif
50    continue
      if(nbs1.gt.nbpmx) then
        call scrtch(' trop de sommets genere on de fait rien ')
        return
      endif
 
      do 55 i=nbs+1,nbs1
         nsorig(i)=work(trii+nsorig(i))
55    continue
c
c     copie des aretbd
c
      do 60 i=1,nba
       if(work(trii+i+nbs).ne.0) then
         nba1 = nba1 + 1
         if(nba1.le.nbamx) then
           aretbd(1,nba1)=work(trii+aretbd(1,i))
           aretbd(2,nba1)=work(trii+aretbd(2,i))
           refa(nba1)=refa(i)
         endif
       endif
60    continue
      if(nba1.gt.nbamx) then
        call scrtch('trop de arete genere,on fait rien ')
        return
      endif
c
c     link des element du sous domaine
c
      tetsd(isd)=finsd
      do 90 ie=nbt+1,nbt1
       reft(ie)=tetsd(isd)
       tetsd(isd)=ie
       do 80 i=1,3
        nsea(i,ie)=work(trii+nsea(i,ie))
80     continue
       if(strfsd(isd).lt.0) then
c        on retourne les triangles si det(trf) <0
         j=nsea(1,ie)
         nsea(1,ie)=nsea(2,ie)
         nsea(2,ie)=j
         apavue(ie) = repavu(apavue(ie))
       endif
90    continue
c
      call rcpnts(2,cr(1,1),nbs,cr(1,nbs+1),nbs1-nbs
     +            ,work(trii+1),work(trii+nbs+1)
     +            ,1.e-5,work(trii+nbs1+1),nbs,nbpcom)
      k=nbs
      do 95  i=nbs+1,nbs1
       if(work(trii+i).gt.nbs.or.work(trii+i).le.0) then
        k=k+1
        work(trii+i)=k
       endif
95    continue
c
      do 110 ie=nbt+1,nbt1
       do 100 i=1,3
          nsea(i,ie)=work(trii+nsea(i,ie))
100    continue
110   continue
c     renumerotation des sommet des aretes
      do 120 i=nba+1,nba1
       aretbd(1,i)=work(trii+aretbd(1,i))
       aretbd(2,i)=work(trii+aretbd(2,i))
120   continue
c      print *,'evlssd: nb d''arete recoller =',nba1-j
c
c     compression du tableau des coordonnees
c
      j = nbs
      do 130 i=nbs+1,nbs1
        if(work(trii+i).le.nbs) then
          call txt2d ('&',1,cr(1,i),cr(2,i))
        else
          j = j + 1
          work(trii+i)=j
          cr(1,j)=cr(1,i)
          cr(2,j)=cr(2,i)
          refs(j)=refs(i)
          abcurv(j)=abcurv(i)
          nsorig(j)=nsorig(i)
          if(refs(j).ne.0) work(abs(refs(j)))=-1
        endif
130   continue
c      print *,'evlssd: nb de point recoller =',nbs1-j,' ssd =',isd
c     &       ,' refsd=',refsd(isd)
c     update de nsorig
      nbs1 = j
      do 135 i=nbs+1,nbs1
         nsorig(i)=work(trii+nsorig(i))
135   continue
c
c     compression du tableau des aretes
c
c      chainage des arete par le plus petit sommet
c      -------------------------------------------
      do 140 i=1,nbs
       work(trii+i)=0
140   continue
      do 150 i=1,nba
       j=max(aretbd(1,i),aretbd(2,i))
       work(trii+nbs+i)=work(trii+j)
       work(trii+j)=i
150   continue
c
c     recherche des aretes communes
c
      j = nba
      call ligh3(-1,-1,fond)
      call draw3(0)
      call thick(.6)
      do 170 i=nba+1,nba1
       k=max(aretbd(1,i),aretbd(2,i))
       if(k.gt.nbs) then
          k = 0
       else
          k=work(trii+k)
       endif
160    continue
       if(k.ne.0) then
         if(    min(aretbd(1,k),aretbd(2,k))
     +      .eq.min(aretbd(1,i),aretbd(2,i))) then
c          l'arete est dupliquee on la saute
           call mov2to(cr(1,aretbd(1,i)),cr(2,aretbd(1,i)))
           call lin2to(cr(1,aretbd(2,i)),cr(2,aretbd(2,i)))
         else 
c           l'arete suivante
            k=work(trii+nbs+k)
            goto 160
         endif
       else
c        on n'a pas trouver l'arete
         j = j+1
         aretbd(1,j)=aretbd(1,i)
         aretbd(2,j)=aretbd(2,i)
         refa(j)=refa(i)
         if(refa(j).ne.0) work(refa(j))=-1
       endif
       if(refa(j).eq.0) then
         print *,'WARNING refa(',j,')=0',' i old =',i
       endif
170   continue      
      nba1 = j
      call thick(.01)
      call ligh3(-1,-1,pafond)
c     boucle sur les element de la bd reference par le sous domaine
c     recolle et generation de element transformer
c
      j = finbd3
      do 190 i=1,finbd3
       if(work(i).eq.-1) then
         j = j + 1
         work(i) = j
         work(trii+j) = i
         work(triii+j) = 0
         if(j.gt.mxbd) goto 190
         bd(3,j)=0.
         bd(4,j)=0.
         bd(5,j)=0.
         nuref(gauche,j)=nuref(gauche,i)
         nuref1(gauche,j)=nuref1(gauche,i)
         nuref2(gauche,j)=nuref2(gauche,i)
         nuref(droit,j)=nuref(droit,i)
         nuref1(droit,j)=nuref1(droit,i)
         nuref2(droit,j)=nuref2(droit,i)
         adp1(j)=adp1(i)
         adp2(j)=adp2(i)
         raison(j)=raison(i)
         nbnode(j)=nbnode(i)
         fissur(j)=fissur(i)
         if(bd(0,i).eq.point) then
           bd(0,j) = point
           bd(1,j) =  trfsd(1,1,isd)*bd(1,i)
     +                + trfsd(1,2,isd)*bd(2,i)
     +                + trfsd(1,3,isd)
           bd(2,j) =  trfsd(2,1,isd)*bd(1,i)
     +                + trfsd(2,2,isd)*bd(2,i)
     +                + trfsd(2,3,isd)
         elseif(bd(0,i).eq.segmen.or.bd(0,i).eq.arc) then
           bd(0,j) = bd(0,i)
           bd(1,j) =  trfsd(1,1,isd)*bd(1,i)
     +                + trfsd(1,2,isd)*bd(2,i)
     +                + trfsd(1,3,isd)
           bd(2,j) =  trfsd(2,1,isd)*bd(1,i)
     +                + trfsd(2,2,isd)*bd(2,i)
     +                + trfsd(2,3,isd)
           bd(3,j) =  trfsd(1,1,isd)*bd(3,i)
     +                + trfsd(1,2,isd)*bd(4,i)
     +                + trfsd(1,3,isd)
           bd(4,j) =  trfsd(2,1,isd)*bd(3,i)
     +                + trfsd(2,2,isd)*bd(4,i)
     +                + trfsd(2,3,isd)
           if(bd(0,i).eq.arc) then
             if(strfsd(isd).eq.1) then
               bd(5,j)= bd(5,i)
             else
               bd(5,j)=-bd(5,i)
             endif
           endif
         elseif(bd(0,i).eq.spline) then
           jspl = j
           bd(0,jspl) = spline
           bd(1,jspl) = bd(1,i)
           bd(2,jspl) = nil
           pt = bd(2,i)
180        continue
           if(pt.ne.0) then
             k = car(pt)
             if(bd(0,k).ne.point) then
               print *,' Fatal ERROR evlssd :la spline ne pointe '
     +                ,' pas sur un point'
               print *,'spline =', i,(bd(j,i),j=0,5)
               print *,'point = ', k,(bd(j,k),j=0,5)
               return
             endif
             if(work(k).le.0.or.work(k).eq.k)then
c              on transforme le point si il ne l'a pas ete deja
               j = j + 1
               work(k) = j
               work(trii+j) = i
               work(triii+j) = k
               bd(0,j) = point
               bd(1,j) =  trfsd(1,1,isd)*bd(1,k)
     +                  + trfsd(1,2,isd)*bd(2,k)
     +                  + trfsd(1,3,isd)
               bd(2,j) =  trfsd(2,1,isd)*bd(1,k)
     +                  + trfsd(2,2,isd)*bd(2,k)
     +                  + trfsd(2,3,isd)
               bd(3,j)=0.
               bd(4,j)=0.
               bd(5,j)=0.
               nuref(gauche,j)=nuref(gauche,k)
               nuref1(gauche,j)=nuref1(gauche,k)
               nuref2(gauche,j)=nuref2(gauche,k)
               nuref(droit,j)=nuref(droit,k)
               nuref1(droit,j)=nuref1(droit,k)
               nuref2(droit,j)=nuref2(droit,k)
               adp1(j)=adp1(i)
               adp2(j)=adp2(i)
               raison(j)=raison(k)
               nbnode(j)=nbnode(k)
               fissur(j)=fissur(k)
             endif
             bd(2,jspl) = cons(work(k),int(bd(2,jspl)))
             pt=cdr(pt)
             goto 180
           endif
           bd(2,jspl)= nrever(int(bd(2,jspl)))
         else
           print *,' fatal ERROR evlssd :type element de SD inconnue'
           print *,' option non programmer '
           print *, i,(bd(k,i),k=0,5)
           return
         endif
       elseif(work(i).eq.0) then
         work(i)=i
       endif
190   continue
      nb3 = j
      if(nb3.gt.mxbd) then
        call scrtch('trop d''element genere dans la bd,on fait rien ')
        return
      endif
c     mis a jours de pointeurs sur la bd refa,refs
c-------------------------------------------------
      do 200 i=nbs+1,nbs1
       if(refs(i).ne.0) then
        refs(i)=work(abs(refs(i)))
       endif
200   continue
      do 210 i=nba+1,nba1
       if(refa(i).ne.0) then
         refa(i)=work(refa(i))
       endif
210   continue
      do 220 i=finbd3+1,nb3
        if( nuref1(gauche,i).le.0.or.nuref1(gauche,i).gt.nb3)  then
          if(nuref1(gauche,i).ne.0) then
           kk1 = work(trii+i)
           kk2 = work(triii+i)
           print *,' BUG ibd',i,' copy de ,',kk1,kk2,
     +       'nuref1', nuref1(gauche,i)
           print *,'       bd = ',i,( bd(kkk,i),kkk=0,5)
           print *,'       bd = ',kk1,( bd(kkk,kk1),kkk=0,5)
           print *,'       bd = ',kk2,( bd(kkk,kk2),kkk=0,5)
          endif
          nuref1(gauche,i)=0
        else
          nuref1(gauche,i)=work(nuref1(gauche,i))
        endif
        if( nuref2(gauche,i).le.0.or.nuref2(gauche,i).gt.nb3)  then
          kk1 = work(trii+i)
          kk2 = work(triii+i)
          if(nuref1(gauche,i).ne.0) then
           print *,' BUG ibd',i,' copy de ,',kk1,kk2,
     +        'nuref1', nuref2(gauche,i)
           print *,'       bd = ',i, ( bd(kkk,i),kkk=0,5)
           print *,'       bd = ',kk1,( bd(kkk,kk1),kkk=0,5)
           print *,'       bd = ',kk2,( bd(kkk,kk2),kkk=0,5)
          endif
          nuref2(gauche,i)=0
        else
           nuref2(gauche,i)=work(nuref2(gauche,i))
        endif
220   continue
      call draw3(0)
      call thick(.1)
      nbs = nbs1
      nba = nba1
      nbt = nbt1
      finbd3 = nb3
c      print *,'evlsasd fin :nba,nbs,nbt,finbd3 =',nba,nbs,nbt,finbd3
      strfsd(isd)=1
      ptorsd(isd)=isd
      do 230 i=1,3
       do 230  j=1,3
        if(i.eq.j) then
           trfsd(i,j,isd) = 1.
        else
          trfsd(i,j,isd) = 0.
        endif
230   continue
      end
