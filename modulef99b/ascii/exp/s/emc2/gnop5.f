      subroutine gnop5(nop5,lnop5,nef,lgpdn,err)
c
c construction du tableau nop5 de nopo pour une triangulation donnee par
c
      include 'emc2_commons.ins'
      integer rfsomm,rfaret,mshele
      external rfsomm,rfaret,mshele
 
      integer lnop5,nop5(lnop5),nef,lgpdn,err
      integer no5l(20),i5,l5,i,j,jb,imin,imax,ra4(4)
     +        ,inig,somm,i11
      lgpdn = 0
      nef=0
      i5 = 0
      do 30 j=1,nbt
       imin=nbsrft
       imax=0
       no5l(4)=mshele(j,no5l(5),ra4)
       if(no5l(4).ne.0) then
         no5l(1)=no5l(4)
         no5l(3)=refsd(reft(j))
         inig = 5 + no5l(4)
         no5l(inig)=4
         i11 = inig + no5l(4)
         do 10 jb=1,no5l(4)
          somm = no5l(4+jb)
          no5l(i11+jb) = rfsomm(somm)
          if(no5l(i11+jb).ne.0) no5l(inig)=min(no5l(inig),3)
          no5l(inig+jb)   = ra4(jb)
          if(no5l(inig+jb) .ne.0) no5l(inig)=2
          imin=min(imin,somm)
          imax=max(imax,somm)
10       continue
         if(no5l(inig).eq.3) then
           do 15 i=1,no5l(4)
            no5l(inig+i) = no5l(i11+i)
15         continue
           no5l(2) = 1 + no5l(4)   
         elseif(no5l(inig).eq.2) then
           no5l(2) = 1 + 2 * no5l(4)   
         else
           no5l(2) = 0
         endif
         if(no5l(2).ne.0) nef = nef +1
         lgpdn = max(lgpdn,imax-imin+1)
         l5 = inig - 1 + no5l(2)
         if(i5+l5.gt.lnop5) then
          err=1
          i5 = i5 + l5
         else
          do 20 i=1,l5
           i5 = i5 + 1
           nop5(i5)= no5l(i)
20        continue
         endif
       endif
30    continue
      lnop5=i5
      return
      end
