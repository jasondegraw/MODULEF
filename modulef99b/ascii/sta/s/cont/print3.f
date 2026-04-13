      SUBROUTINE PRINT3 (IMPRE,PRES1,IDNF,G,GI,ITRAV,RTRAV)
C
C=======================================================================
C     BUT : IMPRESSIONS POUR LA RESOLUTION GAUSS-SEIDEL ACCELEREE :
C           REACTUALISATION DES SEUILS DE GLISSEMENT SUR LE CRITERE
C           SUP DES G(I).
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      INTEGER          IDNF(2,*),ITRAV(*)
      REAL             RTRAV(*)
      DOUBLE PRECISION G(*),GI(*),PRES1(2),SUP,VARR
      COMMON /CTFPAR/  CTFPA1(8),NBNF,CTFPA2(6)
      COMMON /CTFRES/  BIDON,ITERAT,IREACT,CTFRE1(18)
      COMMON /CTFMMG/  CTFMM1(4),SUP,CTFMM2(5)
C
 1000 FORMAT (I19,D20.7)
C
      IW = IINFO ('I')
      IF (IMPRE.LT.10)  THEN
         WRITE (IW,1000)  ITERAT-1,PRES1(1)
         WRITE (IW,1000)  ITERAT  ,PRES1(2)
         PRES1(1) = .0D0
         PRES1(2) = .0D0
      END IF
C
      WRITE (IW,'(/10X,'' ***** REACTUALISATION'',I3,'' SUR LE CRITERE S
     .UP DE G(I) :''/10X,''SUP SUR LES SEUILS DE GLISSEMENT ='',D15.6)')
     .   IREACT,SUP
      IF (IMPRE.GT.10)  THEN
         WRITE (IW,'(10X,''SEUILS DE GLISSEMENT ACTUALISES :''/(8E15.6))
     .')   (SNGL (G(I)),I=1,NBNF)
      ELSE
         NBEQUA = 0
         DO 3 I=1,NBNF
         VARR = DABS (G(I)-GI(I))
         IF (VARR.GT.SUP*1.D-02)  THEN
            NBEQUA = NBEQUA + 1
            ITRAV(NBEQUA) = 2*IDNF(1,I)
            RTRAV(NBEQUA) = G(I)
         END IF
    3    CONTINUE
         IF (NBEQUA.GT.0)  THEN
            WRITE (IW,'(10X,''SEUILS DE GLISSEMENT ACTUALISES :''/(3(I6,
     .E14.6,I6,E14.6)))')  (ITRAV(I),RTRAV(I),I=1,NBEQUA)
         END IF
      END IF
C
      END
