      CHARACTER*80 FUNCTION NOMFSD(NOMGER,NOMSD)
C **********************************************************************
C BUT : CREER UN NOM GENERIQUE
C ----
C       NOMGER : NOM GENERIQUE
C       NOMSD  : NOM DE LA S.D
C **********************************************************************
      CHARACTER*(*) NOMSD,NOMGER,NOM*256
      INTEGER I,J

      IF(NOMGER.EQ.' ') THEN
        NOM = 'SD_MODULEF.'//NOMSD
      ELSE
        NOM = NOMGER//'.'//NOMSD
      ENDIF
      I=0
      NOMFSD=' '
      DO 10 J=1,256
       IF(NOM(J:J).NE.' ') THEN
        I=I+1
        NOMFSD(I:I)=NOM(J:J)
        IF(I.GE.80) RETURN
       ENDIF
   10 CONTINUE
      END
