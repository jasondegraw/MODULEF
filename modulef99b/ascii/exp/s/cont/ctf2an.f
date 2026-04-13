      SUBROUTINE CTF2AN (NUREF,NBNZC,TRIGOG,TVCU,NBGROU,NBNOD,TVCUL)
C
C***********************************************************************
C     BUT : DESCRIPCION DE LOS ANGLES E DE LOS LIMITS DE DESPLACAMENTS
C           NORMALS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1992                 :
C-----------------------------------------------------------------------
C
      CHARACTER*5     TEXTE(6),TXT
      LOGICAL         OC
      INTEGER         NBNOD(NBZC,*),NBGROU(NBZC),NBNZC(NBZC),NUREF(NBZC)
      REAL            TRIGOG(NBZC),TVCU(NBZC),TVCUL(NBZC,*)
      COMMON /CTFPAR/ CTFPA1(5),NBZC,CTFPA2(9)
      COMMON /CTFAIO/ OC,CTFAI1(3),NUMERO
C
 1000 FORMAT (/'  ZONA DE CONTACTE DE REFERENCIA',I3,' :')
 1001 FORMAT (/'  ZONE DE CONTACT DE REFERENCE',I3,' :')
C
      IW = IINFO ('I')
      TEXTE(1) = '-IER '
      TEXTE(2) = '-IERA'
      TEXTE(3) = '-IERE'
      TEXTE(4) = '-EN  '
      TEXTE(5) = '-ENA '
      TEXTE(6) = '-IEME'
C
      ASSIGN 1001 TO IFORM
      IF (OC)  ASSIGN 1000 TO IFORM
      DO 1 I=1,NBZC
      WRITE (IW,IFORM)  NUREF(I)
      NUMERO = 5
      CALL LEGREA (TRIGOG(I))
      NUMERO = 6
      CALL LEGREA (TVCU(I))
    1 CONTINUE
C
      CALL LIMIGY (NUREF,NBNZC,TVCU,NBGROU,NBNOD,TVCUL)
C
      END
