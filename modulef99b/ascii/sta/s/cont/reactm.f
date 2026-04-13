      SUBROUTINE REACTM (AMAT4,AMAT5,AMAT6,UNT,SMCL,IDNF,XMU,GI,G)
C
C=======================================================================
C     BUT : REACTUALISATION DES SEUILS DE GLISSEMENT EN MORSE.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      INTEGER          AMAT4(*),AMAT5(*),IDNF(2,NBNF)
      DOUBLE PRECISION AMAT6(*),C0,G(NBNF),GI(NBNF),SMCL(NTDL),
     .                 UNT(NTDL),XMU(NBZF)
      COMMON /CTFPAR/  NTDL,CTFPA1(5),NBZF,CTFPA2,NBNF,CTFPA3(6)
C
      DO 2 IFR=1,NBNF
      IEQ     = 2*IDNF(1,IFR) - 1
      GI(IFR) = G(IFR)
      C0      = 0.D0
      DO 1 J=AMAT4(IEQ)+1,AMAT4(IEQ+1)
    1 C0      = C0 + AMAT6(J)*UNT(AMAT5(J))
      C0      = C0 - SMCL(IEQ)
    2 G(IFR)  = XMU(IDNF(2,IFR))*DABS (C0)
C
      END
