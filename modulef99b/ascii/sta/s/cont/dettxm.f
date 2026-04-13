      SUBROUTINE DETTXM (M)
C
C***********************************************************************
C     BUT : SUPPRESSION DES FICHIERS TEMPORAIRES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AOUT 1990                    :
C-----------------------------------------------------------------------
C
      CHARACTER*4     CHAR,CHAR4,NOM*10,NOMBS*72,NOMTAS*72
      LOGICAL         SERVAR,SDEX
      INTEGER         M(*)
      COMMON /CTFLOG/ CTFLO1(11),SERVAR,CTFLO2(3)
C
      IMPRE  = IINFO ('BAVARD')
      IF (IMPRE.LE.10)  CALL BAVARD (0)
C
      CHAR = 'L  .'
      CHAR = CHAR4 (INCANO (CHAR,   0,3))
      DO 1 ITAB=1,6
      CHAR = CHAR4 (INCANO (CHAR,ITAB,2))
      NOM  = 'TAB'//CHAR//'DAT'
      CALL TRUNIT (NFFIC)
      CALL OUVRIS (NFFIC,NOM,'UNFORMATTED',0)
      CLOSE (UNIT=NFFIC,STATUS='DELETE')
    1 CONTINUE
C
      IF (.NOT.SERVAR)  THEN
         DO 3 NUMSD=3,11
         CALL RETORN (M,NUMSD,NFSD,NISD,SDEX)
         CLOSE (UNIT=NFSD,STATUS='DELETE')
    3    CONTINUE
      END IF
C
      DO 4 NUMSD=34,35
      CALL RETORN (M,NUMSD,NFSD,NISD,SDEX)
      CLOSE (UNIT=NFSD,STATUS='DELETE')
    4 CONTINUE
C
      IF (IMPRE.LE.10)  CALL BAVARD (IMPRE)
C
      CALL TROUVE (NTY,'*NOC',IANOMB,LNOMB,NUMC,M)
      CALL TROUVE (NTY,'*NOD',IANOMT,LNOMT,NUMC,M)
      CALL IDTANO (M(IANOMB),NOMBS )
      CALL IDTANO (M(IANOMT),NOMTAS)
*
      LBS = 0
      DO 5 I=72,1,-1
      IF (NOMBS(I:I).NE.' ')  THEN
         LBS = I
         GOTO 6
      END IF
    5 CONTINUE
    6 LTAS = 0
      DO 7 I=72,1,-1
      IF (NOMTAS(I:I).NE.' ')  THEN
         LTAS = I
         GOTO 8
      END IF
    7 CONTINUE
*
    8 WRITE (IINFO ('I'),'(//2X,''* NOMS DES FICHIERS RESULTATS :''/2X,
     .''-------------------------------''//4X,''DEPLACEMENTS : '',A/4X,
     .''CONTRAINTES  : '',A)')  NOMBS(:LBS),NOMTAS(:LTAS)
C
      END
