      integer function tproch(xx,yy)
      include 'emc2_commons.ins'
      real v11,v12,v21,v22,xx,yy,aa(3,4)
      integer i,j,k,ie,iep,ie1,isd,nbesd,p3(3),ires
      data p3/2,3,1/
      do 30 isd =1,nbsd
       if(refsd(isd).ne.videsd) then
         if(ptorsd(isd).eq.isd) then
           xx =x
           yy =y
         else
           aa(1,4)=x
           aa(2,4)=y
           aa(3,4)=1.
           do 5 i=1,3
            do 5 j=1,3
             aa(j,i)= trfsd(j,i,isd)
5          continue
           call gauspp (aa,3,4,1.e-6,ires)
           if(ires.ne.0) then
             print *,'ERREUR trf non inversible'
             goto 30
           endif
           xx = aa(1,4)
           yy = aa(2,4)
c          print *,'tproche: x,y = ',x,y,' xx,yy =',xx,yy
         endif
 
         iep = 0
         ie = tetsd(isd)
         nbesd = 0
10       continue
         if(ie.eq.finsd) then
c          print *,'nb d''element du sous domaine ',isd,' est : ',nbesd
           goto 30
         elseif(nsea(1,ie).eq.0) then
c          suppression des element vides
           if(iep.eq.0) then
             tetsd(isd)=reft(ie)
           else
             reft(iep)=reft(ie)
           endif
c          chainage des elements vide
c           print *,'tproch: on dechaine l''element ',ie,reft(ie),finsd
           ie1 = reft(ie)
           reft(ie) = freetr
           freetr = ie
           ie = ie1
           goto 10
         else
           nbesd = nbesd + 1
           iep = ie
           ie=reft(iep)
c          test de rejection rapide sur la boite comptant le triangle ie
           i = nsea(1,iep)
           j = nsea(2,iep)
           k = nsea(3,iep)
           if(xx.lt.min(cr(1,i),cr(1,j),cr(1,k))) goto 10
           if(xx.gt.max(cr(1,i),cr(1,j),cr(1,k))) goto 10
           if(yy.lt.min(cr(2,i),cr(2,j),cr(2,k))) goto 10
           if(yy.gt.max(cr(2,i),cr(2,j),cr(2,k))) goto 10
c          test de rejection exacte  
           do 20 k=1,3
            i=nsea(k,iep)
            j=nsea(p3(k),iep)
            v11=cr(1,j)-cr(1,i)
            v21=cr(2,j)-cr(2,i)
            v12=xx-cr(1,i)
            v22=yy-cr(2,i)
            aireta(k)=v11*v22-v12*v21
            if((aireta(k)).lt.0.) then
              goto 10
            endif
20         continue
           adrssd = isd
           tproch = iep
           return
         endif
       endif
30    continue
      print *,' on n''a pas  designe de triangle'
      adrssd = 0
      tproch = 0
      end
