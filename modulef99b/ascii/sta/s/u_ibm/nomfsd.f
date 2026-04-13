      CHARACTER*80 FUNCTION NOMFSD(NOMGER,NOMSD)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : Creer un nom generique
C ----
C       NOMGER : nom generique
C       NIMSD  : nom de la S.D.
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*(*) NOMSD, NOMGER, NOM*256
      INTEGER I
*
      IF (NOMGER.EQ.' ') THEN
         NOM='SD_MEF.'//NOMSD
      ELSE
         NOM=NOMGER//'.'//NOMSD
      ENDIF
      I=0
      NOMFSD=' '
      DO 10 J=1,256
         IF (NOM(J:J).NE.' ') THEN
            I=I+1
            NOMFSD(I:I)=NOM(J:J)
            IF (I.GE.80) RETURN
         ENDIF
   10 CONTINUE
*
      RETURN
      END
