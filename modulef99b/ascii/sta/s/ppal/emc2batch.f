      program emc2batch
c----------------------------------------------------
      integer mxbdx,mxlistx
      parameter(mxbdx=10000,mxlistx=50000)
      integer nbpmxx,nbamxx,nbtmxx,nbsdmxx,lworkx
      parameter(nbpmxx=50000,nbamxx=10000,nbtmxx=2*nbpmxx-2,nbsdmxx=2000
     +         ,lworkx=11*nbpmxx+nbtmxx)
c----------------------------------------------------
      include 'ext_flisp_g.ins'
      include 'emc2_commons_g.ins'
      common /F3D6/idevic
      integer idevic

      character*256 namebd,amfmt
c----------------------
      mxbd=mxbdx
      mxlist= mxlistx
      nbpmx=nbpmxx
      nbamx=nbamxx
      nbtmx=nbtmxx
      nbsdmx=nbsdmxx
      lwork=lworkx
      idevic=0
c------------------
      rayon=1.
      distan=1.
      angle=0.
      raport=1.
      nombre=0
      copies=0
      echel=1.
      numer=0.
      nureff=0
      nbintr=1
      lgintr=1.
      nudsd=1
      raisoo=1.
      cosmnt =  cos(5*pi/180.)
      cosmxt =  cos(175.*pi/180.)
      cosmnq =  cos(5*pi/180.)
      cosmxq =  cos(175.*pi/180.)
      mkelem = .true.
      nbt=0
      nbs=0
      nba=0
      nbsd=0
 
c     pas interpretation sur fichier on fait getxy
      ptintr=0
c     pas de trace
      trace=0
      tracex=' '
c     application initiale : appli2
      appli=apli2
      call inilst
      print *,'nom de la bd emc2  sans suffix (in)'
      read '(a)',namebd
      i=longg(namebd)
      if(i.eq.0) stop 'NOM VIDE'
      print *,' Ouverture de "',namebd(:i)//'.emc2_bd','"'
      call trunit(nfbd)
      open(nfbd,file=namebd(:i)//'.emc2_bd',status="old")
      call restbd (nfbd)
      close(nfbd)
      call bd2bd3 (err)
      call ecrmsh
      end
c---------------------------------------------------------------
      SUBROUTINE perfgn(instru,v1,v2,v3,i1,i2,i3,ich,string)
      CHARACTER *(*)STRING
      REAL V1(*),V2(*),V3(*)
      INTEGER INSTRU,I1,I2,I3,ICH(*)
      END
c---------------------------------------------------------------
      SUBROUTINE itrctg(instru,t1,t2,t3,it1,it2,it3,string)
      CHARACTER *(*)STRING
      REAL T1(*),T2(*),T3(*)
      INTEGER INSTRU,IT1(*),IT2(*),IT3(*)
      END
