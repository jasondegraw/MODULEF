      subroutine gibbsv (ptvoi,vois,lvois,w,v,err)
      include 'emc2_commons.ins'
      integer ptvoi(nbs+1),vois(lvois),w(nbs),err
      integer lvois,v(3*nbt)
      integer i,j,k,ss,t,iii,ptv,ptv1

      err = 1
      do 10 i=1,nbs
       w(i)=-1
       ptvoi(i)=0
10    continue
      ptvoi(nbs+1)=0
      do 20 i=1,nbt
       if(nsea(1,i).gt.0) then
         do 15 j=1,3
          ss = nsea(j,i)
          ptvoi(ss+1) = ptvoi(ss+1) + 1
          w(ss)=0
15       continue
       endif
20    continue
      do 21 i=1,nbs
       ptvoi(i+1)=ptvoi(i+1)+ptvoi(i)
21    continue
      do 23 i=1,nbt
       if(nsea(1,i).gt.0) then
         do 22 j=1,3
          ss = nsea(j,i)
          ptvoi(ss) = ptvoi(ss)+1
          v(ptvoi(ss)) = i
22       continue
       endif
23    continue
      ptv1 = 0
      iii = 1
      do 50 i=1,nbs
         ptv = ptv1+1
         ptv1 = ptvoi(i)
         ptvoi(i) = iii
         do 40 j=ptv,ptv1
          t = v(j)
          do 30 k=1,3
           ss =  nsea(k,t)
           if(w(ss).ne.i) then
             w(ss)=i
             if(iii.gt.lvois) then
               err=2
               call scrtch('pas assez de place memoire')
               return
             endif
             vois(iii) = ss
             iii = iii + 1
           endif
30        continue
40       continue
c         print *,' i=',i,' ptvoi=',ptvoi(i)
c     +          ,'v=',(vois(k),k=ptvoi(i),iii-1)
50    continue
      ptvoi(nbs+1)=iii
      lvois = iii-1
      err=0
      end
