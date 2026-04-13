      SUBROUTINE RESOPD (MUA5,MUA4,LIMLIG,LIMCOL,NTYP,TVCU,G,UNT,SMCL)
C
C***********************************************************************
C     BUT : ALGORITHME DE GAUSS-SEIDEL SURRELAXE PROJETE APPLIQUE A LA
C           RESOLUTION DU SYSTEME LINEAIRE D'UN PROBLEME DE CONTACT
C           AVEC FROTTEMENT, POUR UN STOCKAGE PROFIL.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1990                 :
C-----------------------------------------------------------------------
C
      INTEGER          LIMCOL(NTDL),LIMLIG(NTDL),MUA4(NTDL+1),
     .                 NTYP(NTDL,2)
      DOUBLE PRECISION C,OMEGA,G(*),GF,MUA5(*),OMEG1,SMCL(NTDL),TVCU(*),
     .                 UNT(NTDL),UTT,UTT0,VL
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
      COMMON /CTFRES/  IBID0,CTFRE1(7),OMEGA,CTFRE2(11)
C
      OMEG1  = 1.D0-OMEGA
      NONC   = 0
      NONF   = 0
C
C - - PARCOURS DES EQUATIONS
C
      DO 3 IEQ=1,NTDL
C
      ICOD = NTYP(IEQ,1)
      C    = 0.D0
      KS   = MUA4(IEQ) + 1
      MIN  = LIMLIG(IEQ)
      KU   = MIN
      DO 1 IEL=1,IEQ-MIN
      C    = C  + MUA5(KS)*UNT(KU)
      KS   = KS + 1
    1 KU   = KU + 1
      IDEC = 0
      DO 2 JEQ=IEQ+1,LIMCOL(IEQ)
      IDEC = IDEC + 1
      IF (LIMLIG(JEQ).LE.IEQ)  THEN
         KS   = MUA4(JEQ+1) - IDEC
         C    = C + MUA5(KS)*UNT(JEQ)
      END IF
    2 CONTINUE
      KD   = MUA4(IEQ+1)
      UTT  = (SMCL(IEQ) - C)/MUA5(KD)
C
C - - COMPOSANTE TANGENTIELLE (D.L. 2) : FROTTEMENT (CODE 4)
C
      IF (ICOD.EQ.4)  THEN
         NONF = NONF+1
         GF   = G(NONF)/MUA5(KD)
         UTT0   = UTT
         UTT    = UTT - GF
         IF (UTT.LT.0.D0)  THEN
            UTT = UTT0 + GF
            IF (UTT.GT.0.D0)  UTT = 0.D0
         END IF
         UNT(IEQ) = OMEG1*UNT(IEQ) + OMEGA*UTT
      ELSE
         UNT(IEQ) = OMEG1*UNT(IEQ) + OMEGA*UTT
C
C - - COMPOSANTE NORMALE (D.L. 1) : CONTACT SYMETRIQUE (CODE 2)
C
         IF (ICOD.EQ.2)  THEN
            NONC = NONC + 1
            VL   = TVCU(NONC)
            IF (UNT(IEQ).GT.VL)  UNT(IEQ) = VL
         END IF
C
      END IF
C
    3 CONTINUE
C
      END
