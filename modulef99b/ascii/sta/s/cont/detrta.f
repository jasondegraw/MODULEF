      SUBROUTINE DETRTA
C
C***********************************************************************
C     BUT : DESTRUSIR LOS FICHIERS DEL TRABALH.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1991                 :
C-----------------------------------------------------------------------
C
      CHARACTER*4     CHAR,CHAR4,NOM*10
C
      IMPRE  = IINFO ('BAVARD')
      CALL BAVARD (0)
      CHAR = 'L 0.'
      DO 1 ITAB=1,6
      CHAR = CHAR4 (INCANO (CHAR,ITAB,2))
      NOM  = 'TAB'//CHAR//'DAT'
      CALL TRUNIT (NFFIC)
      CALL OUVRIS (NFFIC,NOM,'UNFORMATTED',0)
      CLOSE (UNIT=NFFIC,STATUS='DELETE')
    1 CONTINUE
      CALL BAVARD (IMPRE)
C
      END
