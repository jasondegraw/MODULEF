      subroutine ecrmsh
      include 'emc2_commons.ins'
      integer  i,ii,j,err,nf
      integer nbselem,lsomm(4),rfelem,ra4(4)
      character*80 type,fichie,forme*11
      character*10 yes 
      integer rfsomm,rfaret,mshele
      external rfsomm,rfaret,mshele
 
5     continue
      if(nbt.eq.0) then
       call scrtch(' il n''y a rien a ecrire ')
       return
      endif
       call intext('donnez le type du maillage '                        #FR
C      call intext('give the type of mesh '                             #GB
     +          //'(nopo am am_fmt mesh amdba msh ftq msh_emc2):'
     +         ,50,type,ii)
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
        call scrtch('mauvais type : '''//type(1:ii)//''' recommencez')
        goto 5
      endif
10    continue
       call intext('donnez le prefix des noms de fichiers '             #FR
     +     //'type(1:ii)'//' de generation:',50,fichie,i)               #FR
C      call intext('give the prefix part of file''s names: '            #GB
C     +     //'type(1:ii)'//' for generation:',50,fichie,i)             #GB
      if(i.eq.0) then
        call scrtch('nom de fichier vide, on abandonne !')              #FR
C       call scrtch('file name empty => cancel !')                      #GB

        return
      endif
      fichie(i+1:)=type
      if(fouvri(nf,fichie(:i+ii),forme,0).ne.0) then
        call scrtch('pb dans open de votre fichier, changer de nom.')   #FR
C       call scrtch('pb in open of your file, change the name.')        #GB
        goto 10
      endif
      call scrtch ('open du fichier '//forme//' de nom:'//fichie(:i+ii))
c-----on compresse le maillage -----------------
      call genadj(work(nbpmx+1),xwork(nbpmx+1)
     +           ,work(3*nbpmx+1),nbpmx+nbtmx)
      nuref(gauche,0) = 0
      err = 0
      if(type.eq.exmsh) then   ! .msh_emc2  (ancient .mesh )
        call ecrms1(nf,work,work(mxbd+2))
      elseif(type.eq.exmesh) then ! vrais  .mesh
         write (nf,*) 'MeshVersionFormatted',0
         write (nf,*) 'Dimension'
         write (nf,*) 2
         write (nf,*) 'Vertices'
         write (nf,*) nbsrft
         do j=1,nbsrft
           write (nf,*)(cr(i,nsorig(j)),i=1,2),rfsomm(j)
         enddo
         if(nba.gt.0)then
           write (nf,*) 'Edges'
           write (nf,*) nba
           do j=1,nba
             write (nf,*) (aretbd(i,j),i=1,2),rfaret(0,-j)
           enddo
         endif
         if(nbtria.gt.0)then
           write (nf,*) 'Triangles'
           write (nf,*) nbtria
           do j=1,nbt
             nbselem=mshele(j,lsomm,ra4)
             if(nbselem.eq.3)then
               write(nf,*) (lsomm(i),i=1,nbselem),refsd(reft(j))
             endif
           enddo
         endif
         if(nbquad.gt.0)then
           write (nf,*) 'Quadrangles'
           write (nf,*) nbquad
           do j=1,nbt
             nbselem=mshele(j,lsomm,ra4)
             if(nbselem.eq.4) then
               write(nf,*) (lsomm(i),i=1,nbselem),refsd(reft(j))
             endif
           enddo
         endif
         write (nf,*) 'End'
      elseif(type.eq.exnopo) then
cold        call ecrnop(tri,nbtmx*2+1,nf,err)
c--      verif ref ssd 
        j = 0
        do i = 1, nbsd
          if(       refsd(i).eq.0
     +       .and.  refsd(i).ne. videsd.
     +       and.   tetsd(ptorsd(i)).gt.0 ) j = j +1
        enddo
        if(j.ne.0) then
 20      continue
C        call intext('Be carefull some ref. domain are equal to 0  '    #GB
C    +    // '(Bug in comaco), do you continue (y,n)  ',10,yes,i)       #GB
         call intext('Attention , il y a des ref de sous domaine nulle '#FR
     +    // '(Bug dans comaco), On continue  (o,n)  ',10,yes,i)        #FR
         if(i.ne.1) then
            goto 20
         elseif(    yes(1:1).eq.'n'.or.yes(1:1).eq.'N') then
C          on ne fait rien 
         elseif(     yes(1:1).ne.'y'.and.yes(1:1).ne.'Y'
     +          .and.yes(1:1).ne.'o'.and.yes(1:1).ne.'O') then
           goto 20
         else
            call ecrnop(work,lwork,nf,err)
         endif
        else
           call ecrnop(work,lwork,nf,err)
        endif
      elseif(type.eq.exam)then
         write (nf) nbsrft,nbt
         write (nf) ((nsea(i,j),i=1,3),j=1,nbt)
     +             ,((cr(i,nsorig(j)),i=1,2),j=1,nbsrft)
     +             ,( refsd(reft(i)),i=1,nbt)
     +             ,( rfsomm(i)     ,i=1,nbsrft)
      elseif(type.eq.examfm)then
         write (nf,*) nbsrft,nbt,'  -- nbs,nbt '
         write (nf,'(2(3(1x,     i6),3x))') ((nsea(i,j),i=1,3),j=1,nbt)
         write (nf,'(2(2(1x,1pe14.6),3x))')
     +            ((cr(i,nsorig(j)),i=1,2),j=1,nbsrft)
         write (nf,'(10(1x,i7))')           ( refsd(reft(i)),i=1,nbt)
         write (nf,'(10(1x,i7))')           ( rfsomm(i),i=1,nbsrft)
      elseif(type.eq.'.msh')then
         write (nf,*) nbsrft,nbt,nba
         write (nf,'(1(2(1x,1pe14.6),3x,i5))')
     +            ((cr(i,nsorig(j)),i=1,2),rfsomm(j),j=1,nbsrft) 
         write (nf,'(1(3(1x,     i6),3x,i5))') ((nsea(i,j),i=1,3)
     +               ,reft(j),j=1,nbt)
         write (nf,'(1(2(1x,     i6),3x,i5))')((aretbd(i,j),i=1,2)
     +               ,rfaret(0,-j),j=1,nba)
      elseif(type.eq.'.ftq')then
         write (nf,*) nbsrft,nbtria+nbquad,nbtria,nbquad
         do j=1,nbt
           nbselem=mshele(j,lsomm,ra4)
           if(nbselem.ne.0) then
              write(nf,*) nbselem,(lsomm(i),i=1,nbselem)
     +             ,refsd(reft(j))
           endif
         enddo
         write (nf,'(1(2(1x,1pe14.6),3x,i5))')
     +            ((cr(i,nsorig(j)),i=1,2),rfsomm(j),j=1,nbsrft) 
      elseif(type.eq.examdb)then
         write (nf,*) nbsrft,nbt,'  -- nbs,nbt '
         write (nf,'(1(1x,i10,2(1x,1pe15.7),4x,i5))')
     +     (i,(cr(j,nsorig(i)),j=1,2) , rfsomm(i) ,i=1,nbsrft)
         write (nf,'(1(1x,i6,3(1x,i6),4x,i5))')
     +     (j,(nsea(i,j),i=1,3),refsd(reft(j)),j=1,nbt)
      else
        call scrtch('ERREUR ecrmsh dans les types '//type(2:ii))
        err=1
      endif
      if(err.ne.0) then
        call scrtch('ERREUR generation pas assez de place memoire')
        close (nf,status='delete')
      else
       close (nf)
      endif
      call chtrgl
      end
