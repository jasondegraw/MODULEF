      subroutine addmsh 
      include 'emc2_commons.ins'
      integer  i,ii,j,err,nf,cas
      character*80 type,fichie,forme*11,buf*132,cherr
      integer nbt1,nbs1,nbsd1,nba1,nbd3,k,ftq(10),nbq1,nbe1
      real fx,fy,mx,my,mmx,mmy,hx,hy,pmin(2),pmax(2)
      logical setapavue 
5     continue
       call intext('donnez le type du maillage '                        #FR
     +          //'(nopo am am_fmt mesh amdba msh ftq msh_emc2):'       #FR
     +          ,50,type,ii)                                            #FR
C      call intext('give the type of mesh '                             #GB
C    +          //'(nopo am am_fmt mesh amdba msh ftq msh_emc2):'       #GB
C    +          ,50,type,ii)                                            #GB
      if(ii.eq.0.or.type.eq.'MSH_EMC2'.or.type.eq.'msh_emc2') then
        forme='formatted'
        type = exmsh
        ii = len(exmsh)
      elseif(type.eq.'MESH'.or.type.eq.'mesh') then
        forme='formatted'
        type = exmesh
        ii = len(exmesh)
      elseif(type.eq.'NOPO'.or.type.eq.'nopo') then
        forme='unformatted'
        type = exnopo
        ii = len(exnopo)
      elseif(type.eq.'AM'.or.type.eq.'am') then
        forme='unformatted'
        type = exam
        ii = len(exam)
      elseif(type.eq.'AM_FMT'.or.type.eq.'am_fmt') then
        forme='formatted'
        type = examfm
        ii = len(examfm)
      elseif(type.eq.'MSH'.or.type.eq.'msh') then
        forme='formatted'
        type = '.msh'
        ii = len('.msh')
      elseif(type.eq.'FTQ'.or.type.eq.'ftq') then
        forme='formatted'
        type = '.ftq'
        ii = len('.ftq')
      elseif(type.eq.'AMDBA'.or.type.eq.'amdba') then
        forme='formatted'
        type = examdb
        ii = len(examdb)
      else
C        call scrtch('bad type : '''//type(1:ii)//''' retry')           #GB
         call scrtch('mauvais type : '''//type(1:ii)//''' recommencez') #FR
        goto 5
      endif
10    continue
       call intext('donnez le prefix des noms de fichiers de'           #FR
     +             //' generation:',50,fichie,i)                        #FR
C      call intext('Give the prefix part of files name generation:'     #GB
C    +          ,50,fichie,i)                                           #GB
      if(i.eq.0) then
        call scrtch('nom de fichier vide, on abandonne !')              #FR
C       call scrtch('file name empty => cancel !')                      #GB
       return
      endif
      fichie(i+1:)=type
      if(fouvri(nf,fichie(:i+ii),'old,'//forme,0).ne.0)then
        if(type .eq. exmsh)then ! on essaie l'ancienne extension ( .mesh )
          print*,'Essaie ancienne version en  .mesh'
          fichie(i+1:)='.mesh'
          ii=len('.mesh')
          if(fouvri(nf,fichie(:i+ii),'old,'//forme,0).ne.0)then
            call scrtch('pb dans open de votre fichier  .mesh')
            goto 10
          endif
        else
          call scrtch('pb dans open de votre fichier, changer de nom.')
          goto 10
        endif
      endif
      call scrtch ('open du fichier '//forme//' de nom:'//fichie(:i+ii))
c-----------------------------------------------------------------------
c
      nuref(gauche,0) = 0
      nuref(droit,0) = 0
      err = 0
      cas  = 1 000 000
      setapavue = .false.
      nbd3 = finbd3
      nba1 = nba
      nbsd1 = nbsd
      if(type.eq.exmsh) then ! .msh_emc2  (ancient .mesh )
        call addms1(nf,work,nbt1,nbs1,nba1,nbsd1,nbd3,err)
        if(err.ne.0) goto 1000
        if(nbd3.gt.mxbd) goto 2000
        cas = 10
      elseif(type.eq.exmesh) then  ! vrais .mesh
        call rdmesh(nf,work,nbt1,nbs1,nba1,nbsd1,nbd3,err)
        if(err.ne.0) goto 1000
        if(nbd3.gt.mxbd) goto 2000
        cas = 1
        setapavue = .true.
      elseif(type.eq.exnopo) then
        call addnop(work(3*nbpmx+1),nbtmx*2+1,nf,nbt1,nbs1,err)
        if(err.ne.0) goto 1000
        cas  = 2
      elseif(type.eq.exam)then
        read (nf,err = 1000,end=3000) nbs1,nbt1
        nbs1 = nbs + nbs1
        nbt1 = nbt + nbt1
        if(nbt1.gt.nbtmx.or.nbs1.gt.nbpmx) goto 2000
        read (nf,err = 1000,end=3000)
     +                 ((nsea(i,j),i=1,3),j=nbt+1,nbt+nbt1)
     +                ,((cr(i,j),i=1,2),j=nbs+1,nbs+nbs1)
     +                ,( reft(i),i=nbt+1,nbt+nbt1)
     +                ,( refs(i),i=nbs+1,nbs+nbs1)
        cas = 1
      elseif(type.eq.examfm)then
        read (nf,*,err=1000) nbs1,nbt1
        nbs1 = nbs + nbs1
        nbt1 = nbt + nbt1
        if(nbt1.gt.nbtmx.or.nbs1.gt.nbpmx) goto 2000
        read (nf,*,err=1000,end=3000) ((nsea(i,j),i=1,3),j=nbt+1,nbt1)
        read (nf,*,err=1000,end=3000) ((cr(i,j),i=1,2),j=nbs+1,nbs1)
        read (nf,*,err=1000,end=3000) ( reft(i),i=nbt+1,nbt1)
        read (nf,*,err=1000,end=3000) ( refs(i),i=nbs+1,nbs1)
        cas = 1
      elseif(type.eq.examdb)then
        read (nf,*,err=1000) nbs1,nbt1
        nbs1 = nbs + nbs1
        nbt1 = nbt + nbt1
        if(nbt1.gt.nbtmx.or.nbs1.gt.nbpmx) goto 2000
        read (nf,*,err=1000,end=3000)
     +        (k,(cr(i,k+nbs),i=1,2),refs(k+nbs),j=nbs+1,nbs1)
        read (nf,*,err=1000,end=3000)
     +        (k,(nsea(i,k+nbt),i=1,3),reft(k+nbt),j=nbt+1,nbt1)
        cas = 1
      elseif(type.eq.'.msh')then
        read (nf,*,err=1000) nbs1,nbt1
        nbs1 = nbs + nbs1
        nbt1 = nbt + nbt1
        if(nbt1.gt.nbtmx.or.nbs1.gt.nbpmx) goto 2000
        read (nf,*,err=1000,end=3000)
     +        ((cr(i,j),i=1,2),refs(j),j=nbs+1,nbs1)
        read (nf,*,err=1000,end=3000)
     +        ((nsea(i,j),i=1,3),reft(j),j=nbt+1,nbt1)
        cas = 1
      elseif(type.eq.'.ftq')then
        err=0
        read (nf,*,err=1000) nbs1,nbe1,nbq1,nbt1
        nbs1 = nbs + nbs1
        nbt1 = nbt + nbt1 + 2* nbq1
        if(nbt1.gt.nbtmx.or.nbs1.gt.nbpmx) goto 2000
        nbt1 = nbt
        do i = 1, nbe1
         err=i
         read (nf,*,err=1000,end=3000) k,(ftq(j),j=1,k+1)
         if(k.eq.3) then
           nbt1=nbt1+1
           nsea(1,nbt1)= ftq(1)
           nsea(2,nbt1)= ftq(2)
           nsea(3,nbt1)= ftq(3)
           reft(nbt1) = ftq(4)
           apavue(nbt1) = 0
         elseif(k.eq.4) then
           nbt1=nbt1+1
           nsea(1,nbt1)= ftq(1)
           nsea(2,nbt1)= ftq(2)
           nsea(3,nbt1)= ftq(3)
           reft(nbt1) = ftq(5)
           apavue(nbt1) = 3
           nbt1=nbt1+1
           nsea(1,nbt1)= ftq(1)
           nsea(2,nbt1)= ftq(3)
           nsea(3,nbt1)= ftq(4)
           reft(nbt1) = ftq(5)
           apavue(nbt1) = 1
         else
            call scrtch('Big Bug in file .ftq ni triangle,ni quad')
            goto 1000
         endif
        enddo
        err= 100000
        read (nf,*,err=1000,end=3000)
     +        ((cr(i,j),i=1,2),refs(j),j=nbs+1,nbs1)
        cas = 1
        setapavue = .true.
        err=0
      else
        call scrtch('ERREUR addmsh dans les types '//type(2:ii))
        err=1
      endif
100   continue
      close(nf)
      if(err.ne.0) return
      if(cas.eq.1) then
        do 110 i=nbt+1,nbt1
         if(.not. setapavue ) apavue(i)=0
         do 110 j=4,6
          nsea(j,i)=0
110     continue
        do 115 i=nbs+1,nbs1
         nsorig(i)=i
115     continue
      else
c       shift des sommets origne
        do 116 i=nbs+1,nbs1
         nsorig(i)=nsorig(i)+nbs
116     continue
      endif
c     shift des elements -------------------------------------
      do 120 i=nbt+1,nbt1
       do 120 j=1,3
         nsea(j,i)=nsea(j,i)+nbs
         if(nsea(j,i).le.nbs.or.nsea(j,i).gt.nbs1) then
           call scrtch('les elements du maillage lu sont '
     +               //'incorrects, on ne fait rien')
           return
         endif
120   continue
c     shift des aretes --------------------------------------
      do 130 i=nba+1,nba1
       aretbd(1,i)=aretbd(1,i)+nbs
       aretbd(2,i)=aretbd(2,i)+nbs
130   continue
      if(cas.le.9) then
c        def des sous domaines et construction des aretes & bd
         call addref (work,work(nbs1+1),(lwork-nbs1)/3
     +               ,nbs1,nba1,nbt1,nbsd1,nbd3,err)
         if(err.ne.0) then
           write (cherr,'(i10)') err
           call scrtch('le maillage lu est mauvais on ne fait rien'
     +                 //cherr)
           return
         endif
         if(nba1.gt.nbamx.or.nbsd1.gt.nbsd1.or.nbd3.gt.mxbd) then
           print *,'nba1=',nba1,nbamx
           print *,'nbsd1=',nbsd1,nbsdmx
           print *,'nbd3=',nbd3,mxbd
            call scrtch('pas assez de place memoire,on ne fait rien')   #FR
C           call scrtch('not enough memory, nothing is done')           #GB
           return
         endif
      endif
c
      if(nbs1.le.nbs) return
 
      if(cas.lt.1000) then
        pmin(1) = cr(1,1)
        pmin(2) = cr(2,1)
        pmax(1) = cr(1,1)
        pmax(2) = cr(2,1)
        do 140 i=2,nbs1
         pmin(1)= min(cr(1,i),pmin(1))
         pmax(1)= max(cr(1,i),pmax(1))
         pmin(2)= min(cr(2,i),pmin(2))
         pmax(2)= max(cr(2,i),pmax(2))
140     continue
        mmx=(pmin(1)+pmax(1))/2.
        mmy=(pmin(2)+pmax(2))/2.
        fx =(fentre(2)-fentre(1))/2.
        fy =(fentre(4)-fentre(3))/2.
        mx =(pmax(1)-pmin(1))/2.
        my =(pmax(2)-pmin(2))/2.
        if(mx.ne.0.)then
          hx=fx/mx
        else
           hx=fx
        endif
        hy=hx
        if(fy.lt.my*hy)then
           if(my.ne.0.)then
             hy=fy/my
           else
             hy=1.
           endif
           hx=hy
        endif
        if(hx.eq.0..or.hy.eq.0.)then
           hx=1.
           hy=1.
        endif
        masque(1)=mmx-fx*1.05/hx
        masque(2)=mmx+fx*1.05/hx
        masque(3)=mmy-fy*1.05/hy
        masque(4)=mmy+fy*1.05/hy
        echel=hx
        nbt=nbt1
        nbs=nbs1
        nba=nba1
        nbsd=nbsd1
        finbd3=nbd3
       call genadj(work(nbpmx+1)
     +      ,xwork(nbpmx+1),work(3*nbpmx+1),nbpmx+nbtmx)
c        call genadj(ci,tri,nbpmx+nbtmx)
        call chtrgl
2299   format('nb de sommets =',i6,'; nb de triangles =',i6
     +                            ,'; nb de quadrangles =',i6
     +        ,'; nb de sous domaines =',i4,'; nb d''aretes =',i5)
       write (buf,2299) nbsrft,nbtria,nbquad,nbsd,nba
       call scrtch(buf)
      else
        call scrtch('ERREUR dans addmesh')
      endif
      call vbdmsh
      return
1000  continue
      write (cherr,'(i10)') err
      call scrtch('ERREUR de lecture:'//cherr)
      err = 1
      goto 100
2000  continue
      write (cherr,'(i10)') err
      call scrtch('trop de chose on ne fait rien:'//cherr)
      err = 2
      goto 100
3000  continue
      write (cherr,'(i10)') err
      call scrtch('ERREUR fin de fichier: '//cherr)
      err = 3
      goto 100
      end
