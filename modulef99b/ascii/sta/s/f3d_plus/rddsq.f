c---------------------------------------------------------------
      subroutine rddsq(buf,numseq,dsq)
      integer buf(128),numseq,dsq
      character*13 NOMFIL
      LOGICAL OPENED
C
      nums=numseq+1
      itest=0
      read (dsq,rec=nums,err=100,iostat=ios) buf
      return
100   continue
      inquire (dsq,opened=opened)
      if(.not.opened) then
        PRINT*,' ERREURE DE LECTURE, ON VA FAIRE LE OPEN'
        write (NOMFIL,'(''file'',i2,''.f3d_da'')') dsq
        if(NOMFIL(5:5).eq.' ') NOMFIL(5:5)='0'
        PRINT*,' SUR LE FICHIER: ',NOMFIL
        open (dsq,file=NOMFIL,recl=512,access='direct',err=200,
     &      iostat=ios1,status='old')
        PRINT*,' OPEN REUSSI , ON RELANCE LA LECTURE ',NUMSEQ
        read (dsq,rec=nums,err=300,iostat=ios) buf
        PRINT*,'LECTURE REUSSIE'
        return
300     CONTINUE
        PRINT*,'DEUXIEME TENTATIVE DE LECTURE RATEE, ON CONTINUE'
        RETURN
      ELSE
        RETURN
      ENDIF 

200   continue
      PRINT*,'erreur OPEN',IOS1,' dans rddsq sur file ',dsq
      PRINT*,'numseq ',numseq
      CALL TILT
      end
