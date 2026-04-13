      SUBROUTINE RESEQM (IEQ,AMAT6,AMAT4,AMAT5,UXY,SM,C0)
C
C***********************************************************************
C     BUT : CALCUL DU RESIDU POUR UNE EQUATION DONNEE EN STOCKAGE
C           MORSE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JUIN 1991                    :
C-----------------------------------------------------------------------
C
      INTEGER          AMAT4(NTDL+1),AMAT5(*)
      DOUBLE PRECISION AMAT6(*),C0,SM(NTDL),UXY(NTDL)
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
C
      C0   = 0.D0
      KD   = AMAT4(IEQ+1)
      DO 1 J=AMAT4(IEQ)+1,KD-1
    1 C0   = C0 + AMAT6(J)*UXY(AMAT5(J))
      C0   = C0 + AMAT6(KD)*UXY(IEQ) - SM(IEQ)
C
      END
