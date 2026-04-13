      subroutine evlmsh
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
  
      integer isd

      nuref(gauche,0) = 0
      nuref(droit,0) = 0
      do 100 isd = 1,nbsd
       call evlssd (isd)
100   continue
c------on compresse le maillage -----------------
c      call genadj(cr,nsea,aretbd,areadj,nbs,nba,nbt,nbsd,ci,tri
c     &           ,nbpmx+nbtmx,freetr,refs,refa,reft,refsd,tetsd
c     &           ,trfsd,ptorsd,strfsd,videsd,finsd,apavue,nsorig,abcurv
      call genadj(work(nbpmx+1),xwork(nbpmx+1)
     +           ,work(3*nbpmx+1),nbpmx+nbtmx)
c      call genadj(ci,tri,nbpmx+nbtmx)
      call mshfss (0)
      call chtrgl
      end
