      SUBROUTINE IMPR03 (NUREF,TVCU,NBGROU,NBNOD,TVCUL)
C
C***********************************************************************
C     BUT : IMPRESSION DES DONNEES CONCERNANT LES LIMITES DE DEPLACE-
C           MENTS NORMAUX POUR LES ZONES DE CONTACT.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, NOVEMBRE 1990                :
C-----------------------------------------------------------------------
C
      CHARACTER*5     TEXTE(2),TXT,TXTS
      LOGICAL         OC
      INTEGER         NBGROU(NBZC),NBNOD(NBZC,*),NUREF(NBZC)
      REAL            TVCU(NBZC),TVCUL(NBZC,*)
      COMMON /CTFPAR/ CTFPA1(5),NBZC,CTFPA2(9)
      COMMON /CTFAIO/ OC,CTFAI1(4)
C
 1000 FORMAT (/10X,62(1H-)/10X,I3,A,'  ZONA DE CONTACTE, DE REFERENCIA',
     .I3,'  AGUENT',I3,'  SOTA-ZONAS')
 1001 FORMAT (/10X,62(1H-)/10X,I3,A,'  ZONE DE CONTACT, DE REFERENCE',I3
     .,'  AYANT',I3,'  SOUS-ZONES')
 1002 FORMAT (I15,A,'  SOTA-ZONA :',I4,'  NOSES, LIMITA VCU =',E12.4)
 1003 FORMAT (I15,A,'  SOUS-ZONE :',I4,'  NOEUDS, LIMITE VCU =',E12.4)
C
      IW = IINFO ('I')
      TEXTE(1) = '-IERE'
      TEXTE(2) = '-IEME'
      IF (OC)  THEN
         TEXTE(1) = '-IERA'
         TEXTE(2) = '-ENA '
      END IF
C
C - - IMPRESSIONS A L'ECRAN
C
      TXT = TEXTE(1)
      NBSSGR = 0
      DO 2 I=1,NBZC
      IF (TVCU(I).GE.1.E15)  THEN
         NBSSGR = NBSSGR+1
         NBGR   = NBGROU(NBSSGR)
         ASSIGN 1001 TO IFORM
         IF (OC)  ASSIGN 1000 TO IFORM
         WRITE (IW,IFORM)  I,TXT,NUREF(I),NBGR
         ASSIGN 1003 TO IFORM
         IF (OC)  ASSIGN 1002 TO IFORM
         TXTS = TEXTE(1)
         DO 1 J=1,NBGR
         WRITE (IW,IFORM)  J,TXTS,NBNOD(NBSSGR,J),TVCUL(NBSSGR,J)
    1    TXTS = TEXTE(2)
         WRITE (IW,'(10X,62(1H-))')
      END IF
    2 TXT = TEXTE(2)
C
      END
