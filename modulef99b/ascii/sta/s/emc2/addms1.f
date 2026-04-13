      subroutine addms1(nf,refpts,nbt1,nbs1,nba1,nbsd1,nbd3,err)
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
      character* 10 type,ligne*80
      integer nf,refpts(0:mxbd),nbt1,nbs1,nba1,nbsd1,nbd3,err,tetspl
      integer i,j,k,j1,j2
      integer version

      read(nf,*,err=1000,end=1000) nbt1,nbs1,nba1,nbsd1
      nbt1 = nbt + nbt1
      nbs1 = nbs + nbs1
      nba1 = nba + nba1
      nbsd1= nbsd+ nbsd1
      if(nbt1.gt.nbtmx.or.nbs1.gt.nbpmx
     +   .or.nba1.gt.nbamx.or.nbsd1.gt.nbsdmx) then
         err = 1
         return
      endif
      read (nf,'(a)',err=1000,end=1000) ligne
      if(index(ligne,'version0').ne.0) then
        read (nf,*,err=1000,end=1000)
     +              ((cr(i,j),i=1,2),j=nbs+1,nbs1)
        do 1 j=nbs+1,nbs1
          nsorig(j)=j-nbs
          abcurv(j)=0
1       continue
        print*,'fin lecture cr version 0'
      elseif(index(ligne,'version2').eq.0) then
        read (nf,*,err=1000,end=1000)
     +              ((cr(i,j),i=1,2),abcurv(j),j=nbs+1,nbs1)
        do 2 j=nbs+1,nbs1
          nsorig(j)=j-nbs
2       continue
        print*,'fin lecture cr version 0'
      else
        read (nf,*,err=1000,end=1000)
     +            ((cr(i,j),i=1,2)
     +            ,abcurv(j)
     +            ,nsorig(j)
     +            ,j=nbs+1,nbs1)
        print*,'fin lecture cr version 1'
      endif
      read (nf,*,err=1000,end=1000)
      read (nf,*,err=1000,end=1000) ((aretbd(i,j),i=1,2),j=nba+1,nba1)
      print*,'fin lecture aretbd'
      read (nf,'(a)',err=1000,end=1000) ligne
      if(index(ligne,'version2').eq.0) then
        read (nf,*,err=1000,end=1000) ((nsea(i,j),i=1,3),j=nbt+1,nbt1)
        do 3 j=nbt+1,nbt1
         apavue(j)=0
3       continue
        print*,'fin lecture nsea version 0'
      else
        read (nf,*,err=1000,end=1000) ((nsea(i,j),i=1,3)
     +                                 ,apavue(j)       ,j=nbt+1,nbt1)
        print*,'fin lecture nsea version 1'
      endif
      read (nf,*,err=1000,end=1000)
      read (nf,*,err=1000,end=1000) (reft(i),i=nbt+1,nbt1)
      print*,'fin lecture reft'
      read (nf,*,err=1000,end=1000)
      read (nf,*,err=1000,end=1000) (refsd(j),ptorsd(j),strfsd(j)
     +        ,((trfsd(j1,j2,j),j1=1,3),j2=1,3),j=nbsd+1,nbsd1)
      print*,'fin lecture refsd'
      read (nf,*,err=1000,end=1000)
      read (nf,*,err=1000,end=1000) (refs(i),i=nbs+1,nbs1)
      print*,'fin lecture refs'
      read (nf,*,err=1000,end=1000)
      read (nf,*,err=1000,end=1000) (refa(i),i=nba+1,nba1)
      print*,'fin lecture refa'
      read (nf,*,err=1000,end=1000) nbd3
      nbd3 = finbd3+nbd3
      if(nbd3.gt.mxbd) return
      read (nf,'(a)',err=1000,end=1000) ligne
      if(index(ligne,'version2').ne.0) then
        version=2
      elseif(index(ligne,'version0').ne.0) then
        version=0
      else
        version = 1
      endif
      print *,'lecture bd version  ',version
      do 20 j=finbd3+1,nbd3
        if(version.eq.0) then
          read (nf,*,err=1000)  type,(bd(i,j),i=1,5)
     +      ,(nuref(i,j),nuref1(i,j),nuref2(i,j),i=gauche,gauche)
     +      ,nbnode(j),raison(j)
         nuref1(gauche,j)=nuref1(gauche,j)+finbd3
         nuref1(droit,j)=nuref1(gauche,j)+finbd3
         nuref2(gauche,j)=nuref2(gauche,j)+finbd3
         nuref2(droit,j)=nuref2(gauche,j)+finbd3
         fissur(j)=.false.
        elseif(version.eq.1) then
          read (nf,*,err=1000)  type,(bd(i,j),i=1,5)
     +      ,(nuref(i,j),nuref1(i,j),nuref2(i,j),i=gauche,droit)
     +      ,nbnode(j),raison(j),fissur(j)
         nuref1(gauche,j)=nuref1(gauche,j)+finbd3
         nuref1(droit,j)=nuref1(droit,j)+finbd3
         nuref2(gauche,j)=nuref2(gauche,j)+finbd3
         nuref2(droit,j)=nuref2(droit,j)+finbd3
         fissur(j)=.false.
        else
          read (nf,*,err=1000)  type,(bd(i,j),i=1,5)
     +      ,(nuref(i,j),nuref1(i,j),nuref2(i,j),i=gauche,droit)
     +      ,nbnode(j),raison(j),fissur(j)
         nuref1(gauche,j)=nuref1(gauche,j)+finbd3
         nuref1(droit,j)=nuref1(droit,j)+finbd3
         nuref2(gauche,j)=nuref2(gauche,j)+finbd3
         nuref2(droit,j)=nuref2(droit,j)+finbd3
        endif
        if(type.eq.'arc') then
          bd(0,j)=arc
        elseif(type.eq.'segment') then
          bd(0,j)=segmen
        elseif(type.eq.'point') then
          bd(0,j)=point
        elseif(type.eq.'spline') then
          bd(0,j)=spline
          tetspl=nil
          if(nbd3+nint(bd(1,j)).gt.mxbd) return
          do 10  k=1,nint(bd(1,j))
           nbd3 = nbd3 + 1
           bd(0,nbd3)=point
           read (nf,*,err=1000)  type,(bd(i,nbd3),i=1,2)
           tetspl=appenx(tetspl,cons(nbd3,nil))
           if(type.ne.'pt spline') then
             err =100
             bd(0,j)=vide
             return
           endif
           nuref (gauche,nbd3)=0
           nuref (droit,nbd3)=0
           nuref1(gauche,nbd3)=0
           nuref1(droit,nbd3)=0
           nuref2(gauche,nbd3)=0
           nuref2(droit,nbd3)=0
           raison(nbd3)=1.
           nbnode(nbd3)=2
10        continue
          bd(2,j) = tetspl
        else
          bd(0,j)=vide
        endif
20    continue
      do 40 i=nbs+1,nbs1
       if(refs(i).gt.0) then
         refs(i)=refs(i)+finbd3
       elseif(refs(i).lt.0) then
         refs(i)=refs(i)-finbd3
       endif
40    continue
      do 50 i=nba+1,nba1
       if(refa(i).gt.0) then
         refa(i)=refa(i)+finbd3
       elseif(refa(i).lt.0) then
         refa(i)=refa(i)-finbd3
       else
         refa(i)=0
       endif
50    continue
      do 60 i=nbsd+1,nbsd1
       ptorsd(i)=ptorsd(i)+nbsd
       tetsd(i)=finsd
60    continue
c     chanaige  des element d'un meme  sous domaine
      do 70 i=nbt+1,nbt1
        j=reft(i)+nbsd
        reft(i)=tetsd(j)
        tetsd(j)=i
70    continue
      return
1000  continue
      err = 1
      print *,'ERREUR de lecture .msh_emc2 '
      end
