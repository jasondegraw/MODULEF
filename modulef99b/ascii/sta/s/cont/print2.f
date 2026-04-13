      SUBROUTINE PRINT2 (IMPRE,PRES1,IDNF,G,GI,ITRAV,RTRAV)
C
C=======================================================================
C     BUT : IMPRESSIONS POUR LA RESOLUTION ITERATIVE :
C           REACTUALISATION DES SEUILS DE GLISSEMENT.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      LOGICAL          ACTGFR
      INTEGER          IDNF(2,*),ITRAV(*)
      REAL             RTRAV(*)
      DOUBLE PRECISION G(*),GI(*),PRES1(2),SUP,VARR
      COMMON /CTFPAR/  CTFPA1(8),NBNF,CTFPA2(6)
      COMMON /CTFLOG/  CTFLO1(5),ACTGFR,CTFLO2(9)
      COMMON /CTFRES/  BIDON,ITERAT,IREACT,CTFRE1(18)
      COMMON /CTFMMG/  CTFMM1(4),SUP,CTFMM2(5)
      COMMON /CTFROT/  CTFRO1,EPSFR,CTFRO2(8)
C
 1000 FORMAT (I19,D20.7)
C
      IMPRI  = IINFO ('BAVARD')
      IW     = IINFO ('I')
C
      IF (IMPRE.LT.10)  THEN
         WRITE (IW,1000)  ITERAT-1,PRES1(1)
         WRITE (IW,1000)  ITERAT  ,PRES1(2)
         PRES1(1) = .0D0
         PRES1(2) = .0D0
      END IF
C
      IF (ACTGFR)  THEN
         WRITE (IW,'(/10X,''*** REACTUALISATION '',I3/10X,''EPSILON FROT
     .TEMENT ='',E15.6)')      IREACT,EPSFR
         IF (IMPRE.GT.10)  THEN
            WRITE (IW,'(10X,''SEUILS DE GLISSEMENT ACTUALISES :''/(8E15.
     .6))')   (SNGL (G(I)),I=1,NBNF)
         ELSE
            IF (ITERAT.GT.1)  THEN
               IF (ITERAT.GT.2)  THEN
                  NBEQUA = 0
                  DO 2 I=1,NBNF
                  VARR = DABS (G(I)-GI(I))
                  IF (VARR.GT.SUP*1.D-02)  THEN
                     NBEQUA = NBEQUA + 1
                     ITRAV(NBEQUA) = 2*IDNF(1,I)
                     RTRAV(NBEQUA) = G(I)
                  END IF
    2             CONTINUE
                  IF (NBEQUA.GT.0)  THEN
                     WRITE (IW,'(10X,''SEUILS DE GLISSEMENT ACTUALISES :
     .''/(3(I6,E14.6,I6,E14.6)))')  (ITRAV(I),RTRAV(I),I=1,NBEQUA)
                  END IF
               ELSE
                  WRITE (IW,'(10X,''SEUILS DE GLISSEMENT ACTUALISES :''/
     .(8E15.6))')   (SNGL (G(I)),I=1,NBNF)
               END IF
            END IF
         END IF
      END IF
C
      END
