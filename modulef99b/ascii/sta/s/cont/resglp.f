      SUBROUTINE RESGLP (A,MAXA,LIMLIG,LIMCOL,UNT,SM,RES)
C
C***********************************************************************
C     BUT : CALCUL DES RESIDUS POUR UNE MATRICE PROFIL.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JUIN 1990                    :
C-----------------------------------------------------------------------
C
      INTEGER          LIMCOL(NTDL),LIMLIG(NTDL),MAXA(NTDL+1)
      DOUBLE PRECISION A(*),C,RES(NTDL),SM(NTDL),UNT(NTDL)
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
C
      DO 3 IEQ=1,NTDL
C
      C   = 0.D0
      KS  = MAXA(IEQ) + 1
      MIN = LIMLIG(IEQ)
      KU  = MIN
      DO 1 IEL=1,IEQ-MIN
      C   = C + A(KS)*UNT(KU)
      KS  = KS+1
    1 KU  = KU+1
C
      IDEC = 0
      DO 2 JEQ=IEQ+1,LIMCOL(IEQ)
      IDEC = IDEC+1
      IF (LIMLIG(JEQ).LE.IEQ)  THEN
         KS = MAXA(JEQ+1)-IDEC
         C  = C + A(KS)*UNT(JEQ)
      END IF
    2 CONTINUE
      C = C + A(MAXA(IEQ+1))*UNT(IEQ)
C
    3 RES(IEQ) = C - SM(IEQ)
C
      END
