      SUBROUTINE RESEQP (IEQ,MUA5,MUA4,LIMLIG,LIMCOL,UXY,SM,C0)
C
C***********************************************************************
C     BUT : CALCUL DU RESIDU POUR UNE EQUATION DONNEE EN STOCKAGE
C           PROFIL.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1990                 :
C-----------------------------------------------------------------------
C
      INTEGER          LIMLIG(NTDL),LIMCOL(NTDL),MUA4(NTDL+1)
      DOUBLE PRECISION C0,MUA5(*),SM(NTDL),UXY(NTDL)
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
C
      C0   = 0.D0
      KS   = MUA4(IEQ) + 1
      MIN  = LIMLIG(IEQ)
      KU   = MIN
      DO 1 IEL=1,IEQ-MIN
      C0   = C0 + MUA5(KS)*UXY(KU)
      KS   = KS+1
    1 KU   = KU+1
      IDEC = 0
      DO 2 JEQ=IEQ+1,LIMCOL(IEQ)
      IDEC = IDEC+1
      IF (LIMLIG(JEQ).LE.IEQ)  THEN
         KS = MUA4(JEQ+1) - IDEC
         C0 = C0 + MUA5(KS)*UXY(JEQ)
      END IF
    2 CONTINUE
      KD   = MUA4(IEQ+1)
      C0   = C0 + MUA5(KD)*UXY(IEQ) - SM(IEQ)
C
      END
