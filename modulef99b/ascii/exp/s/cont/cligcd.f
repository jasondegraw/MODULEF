      SUBROUTINE CLIGCD (NIVO,BDCL3,BDCL4,AMAT4,AMAT5,AMAT6,SMCL)
C
C***********************************************************************
C     BUT : PRISE EN COMPTE DES CONDITIONS AUX LIMITES SUR UNE
C           MATRICE MORSE (S.D. AMAT) COMPLETE ET SUR LE SECOND MEMBRE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, SEPTEMBRE 1991               :
C-----------------------------------------------------------------------
C
      INTEGER          AMAT4(*),AMAT5(*),BDCL3(3,*)
      DOUBLE PRECISION AMAT6(*),BDCL4(*),DVTG,SMCL(*),VBL
      COMMON /CTFPAR/  NTDL,CTFPA1(2),NB,CTFPA2(7),VTG,CTFPA3(3)
C
      DVTG = DBLE (VTG)
C
C - - VTG = 1.
C
      IF (VTG.LT.10.)  THEN
         DO 5 I=1,NB
         VBL    = BDCL4(I)
         IEQ    = 2*(BDCL3(2,I)-1) + BDCL3(3,I)
         KC     = AMAT4(IEQ) + 1
         KD     = AMAT4(IEQ+1)
         KF     = KD-1
*
         DO 4 J=KC,KF
         IF (NIVO.LT.2)  AMAT6(J) = 0.D0
         ICOL = AMAT5(J)
         LC   = AMAT4(ICOL  ) + 1
         LF   = AMAT4(ICOL+1) - 1
*
         DO 3 K=LC,LF
         IKOL = AMAT5(K)
         IF (IKOL.EQ.IEQ)  THEN
            DO 1 L=2,NTDL+1
            IF (AMAT4(L).GT.K)  THEN
               ILIG = L - 1
               GOTO 2
            END IF
    1       CONTINUE
    2       IF (NIVO.GT.0)  SMCL(ILIG) = SMCL(ILIG) - AMAT6(K)*VBL
            IF (NIVO.LT.2)  AMAT6(K)   = 0.D0
            GOTO 4
         END IF
    3    CONTINUE
    4    CONTINUE
         IF (NIVO.LT.2)  AMAT6(KD) = DVTG
    5    CONTINUE
         IF (NIVO.GT.0)  THEN
            DO 6 I=1,NB
            IEQ       = 2*(BDCL3(2,I)-1) + BDCL3(3,I)
            SMCL(IEQ) = DVTG*BDCL4(I)
    6       CONTINUE
         END IF
C
C - - VTG = 1.0E+15 AU MOINS
C
      ELSE
         DO 7 I=1,NB
         IEQ    = 2*(BDCL3(2,I)-1) + BDCL3(3,I)
         KD     = AMAT4(IEQ+1)
         IF (NIVO.GT.0)  SMCL(IEQ) = AMAT6(KD)*DVTG*BDCL4(I)
         IF (NIVO.LT.2)  AMAT6(KD) = AMAT6(KD)*DVTG
    7    CONTINUE
      END IF
C
      END
