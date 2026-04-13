      SUBROUTINE EQUCHA (SM,NTYP)
C
C***********************************************************************
C     BUT : REPERAGE DANS NTYP DES EQUATIONS CHARGEES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, NOVEMBRE 1991                :
C-----------------------------------------------------------------------
C
      INTEGER          NTYP(NTDL,2)
      DOUBLE PRECISION SM(NTDL)
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
C
      DO 1 IEQ=1,NTDL
      IF (DABS (SM(IEQ)).GT.1.D-30)  THEN
         ICODE = NTYP(IEQ,1)
         IF (ICODE.EQ.0)  THEN
            NTYP(IEQ,1) = 1
         ELSE IF (ICODE.GE.2 .AND. ICODE.LE.3)  THEN
            NTYP(IEQ+1,1) = 1
         END IF
      END IF
    1 CONTINUE
C
      END
