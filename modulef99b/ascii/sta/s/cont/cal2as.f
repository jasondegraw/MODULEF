      SUBROUTINE CAL2AS (LBG,MUA4,LIMLIG,LIMCOL)
C
C***********************************************************************
C     BUT : DETERMINATION DES TABLEAUX LIMLIG ET LIMCOL.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AVRIL 1990                   :
C-----------------------------------------------------------------------
C
      INTEGER          LIMCOL(NTDL),LIMLIG(NTDL),MUA4(NTDL+1)
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
C
      DO 1 IEQ=1,NTDL
    1 LIMLIG(IEQ) = IEQ - MUA4(IEQ+1) + MUA4(IEQ) + 1
C
      DO 3 IEQ=1,NTDL
      LIMITE = IEQ
      IFIN   = MIN0 (IEQ+LBG,NTDL)
      DO 2 J=IEQ+1,IFIN
      IF (LIMLIG(J).LE.IEQ)  LIMITE = J
    2 CONTINUE
    3 LIMCOL(IEQ) = LIMITE
C
      END
