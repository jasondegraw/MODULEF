      SUBROUTINE RESIDM (M,AMAT6,AMAT4,AMAT5,UNT,SM,RES)
C
C***********************************************************************
C     BUT : CALCUL DU RESIDU EN REPERES (N,T) POUR UN STOCKAGE MORSE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      INTEGER          AMAT5(*),M(*),AMAT4(NTDL+1)
      DOUBLE PRECISION AMAT6(*),C0,RES(NTDL),SM(NTDL),SUM,UNT(NTDL)
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
      COMMON /CTFRES/  IBID0,CTFRE1(13),SUM,CTFRE2(5)
C
C - - REMPLACEMENT DE MUA-R PAR MUA-D
C
      CALL CHANRD (M,AMAT6)
C
C - - CALCUL DU RESIDU
C
      SUM  = 0.D0
      DO 2 IEQ=1,NTDL
      C0   = 0.D0
      DO 1 J=AMAT4(IEQ)+1,AMAT4(IEQ+1)-1
    1 C0       = C0 + AMAT6(J)*UNT(AMAT5(J))
      C0       = C0 + AMAT6(AMAT4(IEQ+1))*UNT(IEQ) - SM(IEQ)
      RES(IEQ) = C0
    2 SUM      = SUM + C0*C0
      SUM      = DSQRT (SUM)
C
C - - REMPLACEMENT DE MUA-D PAR MUA-R
C
      CALL CHANDR (M,AMAT6)
C
      END
