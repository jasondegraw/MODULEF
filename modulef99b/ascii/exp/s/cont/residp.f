      SUBROUTINE RESIDP (M,MUA5,MUA4,LIMLIG,LIMCOL,UNT,SM,RES)
C
C***********************************************************************
C     BUT : CALCUL DU RESIDU EN REPERES (N,T) POUR UN STOCKAGE PROFIL.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      INTEGER          LIMCOL(NTDL),LIMLIG(NTDL),M(*),MUA4(NTDL+1)
      DOUBLE PRECISION C0,MUA5(*),RES(NTDL),SM(NTDL),SUM,UNT(NTDL)
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
      COMMON /CTFRES/  IBID0,CTFRE1(13),SUM,CTFRE2(5)
C
C - - REMPLACEMENT DE MUA-R PAR MUA-D
C
      CALL CHANRD (M,MUA5)
C
C - - CALCUL DU RESIDU
C
      SUM  = 0.D0
      DO 3 IEQ=1,NTDL
      C0   = 0.D0
      KS   = MUA4(IEQ)+1
      MIN  = LIMLIG(IEQ)
      KU   = MIN
      DO 1 IEL=1,IEQ-MIN
      C0   = C0+MUA5(KS)*UNT(KU)
      KS   = KS+1
    1 KU   = KU+1
      IDEC = 0
      DO 2 JEQ=IEQ+1,LIMCOL(IEQ)
      IDEC = IDEC+1
      IF (LIMLIG(JEQ).LE.IEQ)  THEN
         KS = MUA4(JEQ+1) - IDEC
         C0 = C0 + MUA5(KS)*UNT(JEQ)
      END IF
    2 CONTINUE
      C0       = C0 + MUA5(MUA4(IEQ+1))*UNT(IEQ) - SM(IEQ)
      RES(IEQ) = C0
    3 SUM      = SUM + C0*C0
      SUM      = DSQRT (SUM)
C
C - - REMPLACEMENT DE MUA-D PAR MUA-R
C
      CALL CHANDR (M,MUA5)
C
      END
