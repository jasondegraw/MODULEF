      subroutine rdmesh(nf,refpts,nbt1,nbs1,nba1,nbsd1,nbd3,err)
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
      character*80 ligne
      integer nf,nbe,nbt1,nbs1,nba1,err,ftq(5)
      integer i,j,k

      print*,'Lecture  .mesh'
      read (nf,'(a)',err=1000,end=1000) ligne
      print*,'>>>>',ligne
      if(index(ligne,'MeshVersionFormatted') .eq. 0) then
        print*,' Mauvaise premiere ligne'
        print*,'>>> "',ligne,'" <<<'
        goto 1000
      endif
 9999 continue
      read (nf,'(a)',err=1000,end=2000) ligne
      print*,'>>>>',ligne
      if(index(ligne,'Dimension').ne.0) then
        read(nf,*,err=1000,end=1000) k
        if(k.ne.2)then
          print*,' mauvaise dimension',k
          goto 1000
        endif
        goto 9999
      elseif(index(ligne,'Vertices').ne.0) then
        read(nf,*,err=1000,end=1000) nbs1
        nbs1 = nbs + nbs1
        if(nbs1.gt.nbpmx) then
          err = 1
          return
        endif
        do j=nbs+1,nbs1
          read (nf,*,err=1000,end=1000) (cr(i,j),i=1,2),refs(j)
        enddo
        goto 9999
      elseif(index(ligne,'Edges').ne.0) then
        read(nf,*,err=1000,end=1000) nba1
        nba1 = nba + nba1
        if(nba1.gt.nbamx) then
          err = 1
          return
        endif
        do j=nba+1,nba1
          read (nf,*,err=1000,end=1000) (aretbd(i,j),i=1,2),refa(j)
        enddo
        goto 9999
      elseif(index(ligne,'Triangles').ne.0) then
        read(nf,*,err=1000,end=1000) nbe
        nbt1 = nbt 
        if(nbt1+nbe.gt.nbtmx) then
          err = 1
          return
        endif
        do j=1,nbe
          read (nf,*,err=1000,end=1000) (ftq(i),i=1,4)
          nbt1=nbt1+1
          nsea(1,nbt1)= ftq(1)
          nsea(2,nbt1)= ftq(2)
          nsea(3,nbt1)= ftq(3)
          reft(nbt1) = ftq(4)
          apavue(nbt1) = 0
        enddo
        goto 9999
      elseif(index(ligne,'Quadrangles').ne.0) then
        read(nf,*,err=1000,end=1000) nbe
        nbt1 = nbt
        if(nbt1+2*nbe .gt. nbtmx) then
          err = 1
          return
        endif
        do j=1,nbe
          read (nf,*,err=1000,end=1000)ftq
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
        enddo
        goto 9999
      else
        print*,'"',ligne,'"'
        goto 9999
      endif

1000  continue
      err = 1
      print *,'ERREUR de lecture .mesh '
      return
 2000 continue
      err=0
      print*,'OK Fin lecture .mesh'
      end
