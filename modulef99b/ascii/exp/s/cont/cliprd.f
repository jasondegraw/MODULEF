      SUBROUTINE CLIPRD (NIVO,BDCL3,BDCL4,MUA4,MUA5,LIMLIG,LIMCOL,SMCL)
C
C***********************************************************************
C     BUT : PRISE EN COMPTE DES CONDITIONS AUX LIMITES SUR UNE
C           MATRICE PROFIL (S.D. MUA) COMPLETE ET SUR LE SECOND MEMBRE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, SEPTEMBRE 1991               :
C-----------------------------------------------------------------------
C
      INTEGER          BDCL3(3,*),LIMCOL(*),LIMLIG(*),MUA4(*)
      DOUBLE PRECISION BDCL4(*),MUA5(*),DVTG,SMCL(*),VBL
      COMMON /CTFPAR/  CTFPA1(3),NB,CTFPA2(7),VTG,CTFPA3(3)
C
      DVTG = DBLE (VTG)
C
C - - VTG = 1.
C
      IF (VTG.LT.10.)  THEN
         DO 3 I=1,NB
         VBL = BDCL4(I)
         IEQ = 2*(BDCL3(2,I)-1) + BDCL3(3,I)
         KC  = MUA4(IEQ) + 1
*
         DO 1 JEQ=LIMLIG(IEQ),IEQ-1
         IF (NIVO.GT.0)  SMCL(JEQ) = SMCL(JEQ) - MUA5(KC)*VBL
         IF (NIVO.LT.2)  MUA5(KC)  = 0.D0
    1    KC   = KC + 1
*
         IDEC = 0
         DO 2 JEQ=IEQ+1,LIMCOL(IEQ)
         IDEC = IDEC + 1
         IF (LIMLIG(JEQ).LE.IEQ)  THEN
            KC = MUA4(JEQ+1) - IDEC
            IF (NIVO.GT.0)  SMCL(JEQ) = SMCL(JEQ) - MUA5(KC)*VBL
            IF (NIVO.LT.2)  MUA5(KC)  = 0.D0
         END IF
    2    CONTINUE
         IF (NIVO.LT.2)  MUA5(MUA4(IEQ+1)) = DVTG
    3    CONTINUE
         IF (NIVO.GT.0)  THEN
            DO 4 I=1,NB
            IEQ       = 2*(BDCL3(2,I)-1) + BDCL3(3,I)
            SMCL(IEQ) = DVTG*BDCL4(I)
    4       CONTINUE
         END IF
C
C - - VTG = 1.0E+15 AU MOINS (SUR VAX)
C
      ELSE
         DO 5 I=1,NB
         IEQ = 2*(BDCL3(2,I)-1) + BDCL3(3,I)
         KD  = MUA4(IEQ+1)
         IF (NIVO.GT.0)  SMCL(IEQ) = MUA5(KD)*DVTG*BDCL4(I)
         IF (NIVO.LT.2)  MUA5(KD)  = MUA5(KD)*DVTG
    5    CONTINUE
      END IF
C
      END
