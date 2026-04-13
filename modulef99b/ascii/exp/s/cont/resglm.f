      SUBROUTINE RESGLM (AMAT6,AMAT4,AMAT5,UNT,SM,RES)
C
C***********************************************************************
C     BUT : CALCUL DES RESIDUS POUR UNE MATRICE MORSE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JUIN 1991                    :
C-----------------------------------------------------------------------
C
      INTEGER          AMAT4(NTDL+1),AMAT5(*)
      DOUBLE PRECISION AMAT6(*),C,RES(NTDL),SM(NTDL),UNT(NTDL)
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
C
      DO 2 IEQ=1,NTDL
      C   = 0.D0
      DO 1 J=AMAT4(IEQ)+1,AMAT4(IEQ+1)
    1 C = C + AMAT6(J)*UNT(AMAT5(J))
    2 RES(IEQ) = C - SM(IEQ)
C
      END
