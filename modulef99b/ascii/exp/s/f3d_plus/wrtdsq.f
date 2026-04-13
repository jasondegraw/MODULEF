      subroutine wrtdsq(buf,numseq,dsq)
      integer buf(128),numseq,dsq
      character*13 NOMFIL
C
      nums=numseq+1
10    continue
      write (dsq,rec=nums,err=100,iostat=ios) buf
      return
100   continue
c      open du file
      write (NOMFIL,'(''file'',i2,''.f3d_da'')') dsq
      if(NOMFIL(5:5).eq.' ') NOMFIL(5:5)='0'
      open (dsq,file=NOMFIL,recl=512,access='direct',err=200,
     &      iostat=ios1,status='old')
      goto 10

200   continue
      PRINT*,'erreur OPEN',IOS1,' dans wrtdsq sur file ',dsq
      PRINT*,'numseq ',numseq
      CALL TILT
      end
