      subroutine mshrnm (renu,iw,rw)
c-----------------------------------------------------------------------
c  but renumeroter la le maillage avec le tableau renu
c-----------------------------------------------------------------------
      include 'emc2_commons.ins'
      integer renu(nbs),iw(nbs)
      real rw(nbs)
      integer i,j
c ----    les triangles
      do 60 i=1,nbt
       if(nsea(1,i).gt.0) then
        do 50 j=1,3
          nsea(j,i)=renu(nsea(j,i))
50      continue
       endif
60    continue
c ----    les aretes frontiere de sous domaine
      do 70 i=1,nba
       aretbd(1,i)=renu(aretbd(1,i))
       aretbd(2,i)=renu(aretbd(2,i))
70    continue
c ----  renum des sommets ------------------
      do 100 j=1,2
       do 80 i=1,nbs
         rw(i) = cr(j,i)
80     continue
       do 90 i=1,nbs
         if(renu(i).ne.0) cr(j,renu(i))=rw(i)
90     continue
100   continue
      do 110 i=1,nbs
       if(renu(i).ne.0) iw(i) = refs(i)
110   continue
      do 120 i=1,nbs
       if(renu(i).ne.0) refs(renu(i))=iw(i)
120   continue
c -----   abcurv  sommets ------------
      do 130 i=1,nbs
       rw(i) = abcurv(i)
130   continue
      do 140 i=1,nbs
        if(renu(i).ne.0) abcurv(renu(i))=rw(i)
140   continue
c -----   nsorig ------------
      do 150 i=1,nbs
       iw(i) = nsorig(i)
150   continue
      do 160 i=1,nbs
        if(renu(i).ne.0) nsorig(renu(i))=renu(iw(i))
160   continue
      end
