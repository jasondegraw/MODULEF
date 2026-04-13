C-----------------------------------------------------------------------
      SUBROUTINE INIDA2(IDSQ,INBSEC)
C     INIT ZONE DA  SUR IDSQ DE INBSEC BLOCS DE 128 MOTS
C     VERSION 16 BITS INBSEC<=255, 32 BITS INBSEC<=2**24
C     CREE:SECTEUR 0
C            1...125 =TETES LISTES DE HASH-CODE
C                126 = -10225
C                127 =NOMBRE DE MOTS DE LA ZONE
C                128 =TETE FREE LISTE
C     CREE:FREE LISTE
C
C
      INTEGER VIDE,SZBLOC,IMX,I,INBSEC,K,L,IDSQ
      logical opened
      character*13 nomfile
C
      DATA VIDE/-1/,SZBLOC/128/
      DATA IMX/16777215/
C
      write (nomfile,'(''file'',i2,''.f3d_da'')') idsq
      if(nomfile(5:5).eq.' ') nomfile(5:5)='0'
      inquire (idsq,opened=opened)
      if(.not.opened) then
      open (idsq,file=nomfile,recl=512,access='direct')
      end if
C
C
      IF(INBSEC.LE.IMX)GOTO 10
      PRINT*,'ERREUR INIDA2:TROP DE BLOCS DEMANDES'
10    CONTINUE
C     INIT SECTEUR  0
      CALL VIRTUE(-1,0,SZBLOC*MIN0(INBSEC,IMX),IDSQ)
C     TETE DE LA FREE LISTE SUR MOT SZBLOC+ 1
      CALL VIRTUE(1,SZBLOC+1,1,SZBLOC)
C     NOMBRE DE MOTS ALLOUES
      CALL VIRTUE(1,SZBLOC*MIN0(INBSEC,IMX),1,127)
C     TETES DES LISTES DE COLISIONS A VIDE
      CALL VIRTUE(1,-10225,1,126)
      DO 1 I=1,125
      CALL VIRTUE(1,VIDE,1,I)
1     CONTINUE
C     INIT  FREE LISTE
      K=MIN0(INBSEC,IMX)-1
      DO 2 I=1,K
      L=SZBLOC*(I+1)
      CALL VIRTUE(1,L+1,1,L)
2     CONTINUE
C     FIN   FREE LISTE
      CALL VIRTUE(1,VIDE,1,L)
      CALL VIRTUE(2,0,0,0)
      RETURN
      END
