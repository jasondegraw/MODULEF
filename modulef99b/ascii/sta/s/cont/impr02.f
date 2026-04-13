      SUBROUTINE IMPR02 (SREF,NUREF,NISO,NBNZC,ITRAV,NREFZ)
C
C***********************************************************************
C     BUT : CALCUL DU NOMBRE DES NOEUDS DE CONTACT ET IMPRESSIONS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, DECEMBRE 1991                :
C-----------------------------------------------------------------------
C
      LOGICAL         MANQUE,OC
      INTEGER         ITRAV(*),NBNZC(NBZC),NISO(*),NREFZ(*),SREF(NOE),
     .                NUREF(NBZC),ZONE
      COMMON /CTFPAR/ CTFPA1,NOE,CTFPA2(3),NBZC,CTFPA3,NBNC,CTFPA4(7)
      COMMON /CTFINT/ CTFIN1(4),MANQUE,CTFIN2(4),NBNDNR,CTFIN3
      COMMON /CTFAIO/ OC,CTFAI1(4)
C
 1000 FORMAT (/10X,62(1H-)/10X,'ZONA DE CONTACTE DE REFERENCIA',I3,',   
     .- ',I5,'  NOSES :'/(13I6))
 1001 FORMAT (/10X,I5,'  NOSE(S) DE CONTACTE SENSA REFERENCIA :',2I6)
 1010 FORMAT (/10X,62(1H-)/10X,'ZONE DE CONTACT DE REFERENCE',I3,',   ',
     .I5,'  NOEUDS :'/(13I6))
 1011 FORMAT (/10X,I5,'  NOEUD(S) DE CONTACT SANS REFERENCE :',2I6)
C
      IW = IINFO ('I')
      ASSIGN 1010 TO IFORM
      IF (OC)  ASSIGN 1000 TO IFORM
      NBNC   = 0
      DO 2 ZONE=1,NBZC
      NUMZON = NUREF(ZONE)
      NBNCI  = 0
      DO 1 INOD=1,NOE
      IF (SREF(INOD).EQ.NUMZON)  THEN
         NBNCI        = NBNCI + 1
         ITRAV(NBNCI) = INOD
      END IF
    1 CONTINUE
      NBNZC(ZONE) = NBNCI
      WRITE (IW,IFORM)  NUMZON,NBNCI,(ITRAV(I),I=1,NBNCI)
    2 NBNC = NBNC + NBNCI
      IF (MANQUE)  THEN
         NBNC = NBNC + NBNDNR
         ASSIGN 1011 TO IFORM
         IF (OC)  ASSIGN 1001 TO IFORM
         WRITE (IW,IFORM)  NBNDNR,(NISO(I),I=1,NBNDNR)
         DO 3 I=1,NBNDNR
         NUMREF = NREFZ(I)
         DO 3 J=1,NBZC
         IF (NUREF(J).EQ.NUMREF)  NBNZC(J) = NBNZC(J) + 1
    3    CONTINUE
      END IF
      IF (OC)  THEN
         WRITE (IW,'(/20X,''NOMBRE TOTAL DE LOS NOSES DE CONTACTE (NBNC)
     . :'',I5/10X,62(1H-))')    NBNC
      ELSE
         WRITE (IW,'(/20X, ''NOMBRE TOTAL DES NOEUDS DE CONTACT (NBNC) :
     .'',I5/10X,62(1H-))')       NBNC
      END IF
C
      END
