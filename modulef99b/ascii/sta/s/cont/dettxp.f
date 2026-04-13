      SUBROUTINE DETTXP (M)
C
C***********************************************************************
C     BUT : SUPPRESSION DES FICHIERS TEMPORAIRES APRES RECHERCHE DU
C           OMEGA OPTIMUM.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AOUT 1990                    :
C-----------------------------------------------------------------------
C
      CHARACTER*4     CHAR,CHAR4,NOM*10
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
         DO 3 NUMSD=3,12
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
      END
