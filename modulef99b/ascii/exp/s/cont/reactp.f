      SUBROUTINE REACTP (MUA4,MUA5,LIMLIG,LIMCOL,UNT,SMCL,IDNF,XMU,GI,G)
C
C=======================================================================
C     BUT : REACTUALISATION DES SEUILS DE GLISSEMENT EN PROFIL.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      INTEGER          MUA4(*),IDNF(2,NBNF),LIMCOL(NTDL),LIMLIG(NTDL)
      DOUBLE PRECISION C0,G(NBNF),GI(NBNF),MUA5(*),SMCL(NTDL),UNT(NTDL),
     .                 XMU(NBZF)
      COMMON /CTFPAR/  NTDL,CTFPA1(5),NBZF,CTFPA2,NBNF,CTFPA3(6)
C
      DO 3 IFR=1,NBNF
      IEQ     = 2*IDNF(1,IFR) - 1
      GI(IFR) = G(IFR)
      C0      = 0.D0
      KS      = MUA4(IEQ)+1
      MIN     = LIMLIG(IEQ)
      KU      = MIN
      DO 1 IEL=1,IEQ-MIN
      C0      = C0 + MUA5(KS)*UNT(KU)
      KS      = KS + 1
    1 KU      = KU + 1
      IDEC    = 0
      DO 2 JEQ=IEQ+1,LIMCOL(IEQ)
      IDEC    = IDEC + 1
      IF (LIMLIG(JEQ).LE.IEQ)  THEN
         KS   = MUA4(JEQ+1) - IDEC
         C0   = C0 + MUA5(KS)*UNT(JEQ)
      END IF
    2 CONTINUE
      C0      = C0 + MUA5(MUA4(IEQ+1))*UNT(IEQ) - SMCL(IEQ)
    3 G(IFR)  = XMU(IDNF(2,IFR))*DABS (C0)
C
      END
