      subroutine addnop(nop5,lnop5x,nf,nbt1,nbs1,err)
      include 'emc2_commons.ins'
      integer lnop5x,nop5(lnop5x),nf,nbt1,nbs1,err
      character*4 ch4
      integer i,j,niveau,netat,ntacm
      integer nop2(27),ndim,ne,nqua,ntri,np,lnop5,ncopnp
      equivalence (ndim,nop2(1)),(nop2(4),ncopnp),(nop2(5),ne)
     +           ,(nop2(8),ntri),(nop2(9),nqua),(nop2(22),np)
      integer nref(8),nopoi(4),npo,i5,ie
      err=1
      rewind (nf)
      read (nf,err=1000,end=1000)
      err=2
      read (nf,err=1000,end=1000) j,(ch4,i=1,29),niveau,netat,ntacm
      if(ch4.ne.'NOPO') then
        err=2
        print *,' on a pas lu une sd nopo mais :',ch4
        return
      endif
      print *,' nb de tableau assoCie :',ntacm,niveau
      if(ntacm.gt.0) then
        do 5 i=0,ntacm
          err=100
          read (nf,end=1000)
5       continue
      endif
      err=2
      read (nf,err=1000,end=1000) j,(nop2(i),i=1,27)
      print *,' ndim=',ndim,'ne=',ne,'ntri=',ntri,'nqua=',nqua
     +       ,'ncopnp=',ncopnp
      if(ne.ne.ntri+nqua) return
      if(ndim.ne.2) return
      nbs1 = nbs + np
      do 6 i=nbs+1,nbs1
       refs(i)=0
       nsorig(i)=i-nbs
6     continue
      err = -1
      nbt1 = nbt + ntri + 2*nqua
      if(nbt1.gt.nbtmx) return
      if(nbs1.gt.nbpmx) return
      err = 3
      if(nop2(25).gt.0) read (nf,end=1000)
      read (nf) j,((cr(i,j),i=1,2),j=nbs+1,nbs1)
      print *,'fin lecture nopo4 (coor)'
      err=5
      read (nf,err=1000,end=1000) lnop5,(nop5(i),i=1,min(lnop5,lnop5x))
      print *,'fin lecture nopo5'
      err = 99
      if(lnop5.gt.lnop5x) then
         call scrtch('Le fichier NOPO est trop gros')
         return
      endif
      i5 = 1
      nbt1 = nbt
      do 20 ie=1,ne
       nbt1=nbt1+1
       call addnp5(nop5,i5,ncopnp,reft(nbt1),npo,nopoi,nref,err)
       if(err.ne.0) return
       if(npo.ne.3.and.npo.ne.4) then
         print *,' le nb de point de l''element est # 3 4',npo
         err = 1004
         return
       endif
c       print *,'t=',ie,',npo=',npo,'reft=',reft(nbt1)
c     &        ,'ref=',(nref(i),i=1,npo+npo)
       nsea(1,nbt1)=nopoi(1)
       nsea(2,nbt1)=nopoi(2)
       nsea(3,nbt1)=nopoi(3)
       nsea(4,nbt1)=nref(npo+1)
       nsea(5,nbt1)=nref(npo+2)
       nsea(6,nbt1)=nref(npo+3)
       apavue(nbt1) = 0
       if(npo.eq.4) then
         apavue(nbt1) = 3
         nsea(6,nbt1)=0
         nbt1 = nbt1+1
         reft(nbt1)=reft(nbt1-1)
         nsea(1,nbt1)=nopoi(1)
         nsea(2,nbt1)=nopoi(3)
         nsea(3,nbt1)=nopoi(4)
         nsea(4,nbt1)=0
         nsea(5,nbt1)=nref(npo+3)
         nsea(6,nbt1)=nref(npo+4)
         apavue(nbt1) = 1
       endif
       do 10 i=1,npo
        refs(nopoi(i)+nbs)=nref(i)
10     continue
20    continue
      err = 0
      print *,' return addnop'
      return
1000  continue
      print *,'ERREUR de lecture'
      end
