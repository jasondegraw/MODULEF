      SUBROUTINE DONNCF (M)
C
C=======================================================================
C     BUT : DONNEES POUR UN PROBLEME DE CONTACT AVEC FROTTEMENT.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      LOGICAL         CDFROT,CDUNIL,MANQUE
      INTEGER         M(*),CIFR
      COMMON /CTFPAR/ CTFPA1(5),NBZC,NBZF,CTFPA2,NBCOEF,CTFPA3(6)
      COMMON /CTFLOG/ CTFLO1(3),CDUNIL,CDFROT,CTFLO2(10)
      COMMON /CTFINT/ CTFIN1(4),MANQUE,NBNDNR,CIFR,CTFIN2(4)
C
      CALL LIBLOG (CDUNIL)
C
C - - LECTURE DES DONNEES DU CONTACT
C
      IF (CDUNIL)  THEN
         CALL LIBENT (NBZC)
C
         CALL READRE (1,'*NRF',IANURE,NBZC,M,NSS)
         DO 1 I=1,NBZC
         CALL LIBENT (M(IANURE-1+I))
    1    CONTINUE
C
         CALL LIBLOG (MANQUE)
         IF (MANQUE)  THEN
            CALL LIBENT (NBNDNR)
            CALL READRE (1,'*NDM',IANDMA,2*NBNDNR,M,NSS)
            DO 2 I=1,2*NBNDNR-1,2
            CALL LIBENT (M(IANDMA-1+I))
    2       CONTINUE
         END IF
C
         CALL TRIVCU (M)
C
C - - LECTURE DES DONNEES DU FROTTEMENT
C
         CALL LIBENT (NBZF)
         IF (NBZF.GT.0)  CDFROT=.TRUE.
C
         IF (CDFROT)  THEN
            IF (NBZF.LT.NBZC)  THEN
               NDIFF = NBZC - NBZF
               CALL READRE (1,'*CNF',IAZNOF,NDIFF,M,NSS)
               DO 3 I=1,NDIFF
               CALL LIBENT (M(IAZNOF-1+I))
    3          CONTINUE
            END IF
            CALL READRE (2,'*MUO',IAMUOR,NBZF,M,NSS)
            CALL LECXMU (M(IAMUOR))
            CALL LIBENT (CIFR)
            IF (CIFR.GT.0)  THEN
               CALL LIBENT (NBCOEF)
               CALL READRE (2,'*GIN',IAGINI,NBCOEF,M,NSS)
               CALL LECGIN (M(IAGINI))
            END IF
         END IF
      END IF
C
      END
