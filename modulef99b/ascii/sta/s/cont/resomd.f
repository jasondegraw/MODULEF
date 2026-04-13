      SUBROUTINE RESOMD (AMAT4,AMAT5,AMAT6,NTYP,TVCU,G,UNT,SMCL)
C
C***********************************************************************
C     BUT : ALGORITHME DE GAUSS-SEIDEL SURRELAXE PROJETE APPLIQUE A LA
C           RESOLUTION DU SYSTEME LINEAIRE D'UN PROBLEME DE CONTACT
C           AVEC OU SANS FROTTEMENT, POUR UN STOCKAGE MORSE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JUIN 1991                    :
C-----------------------------------------------------------------------
C
      INTEGER          AMAT4(NTDL+1),AMAT5(*),NTYP(NTDL,2)
      DOUBLE PRECISION AMAT6(*),C,OMEGA,G(*),GF,OMEG1,SMCL(NTDL),
     .                 TVCU(*),UNT(NTDL),UTT,UTT0,VL
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
      COMMON /CTFRES/  IBID0,CTFRE1(7),OMEGA,CTFRE2(11)
C
      OMEG1  = 1.D0-OMEGA
      NONC   = 0
      NONF   = 0
C
C - - PARCOURS DES EQUATIONS
C
      DO 2 IEQ=1,NTDL
C
      ICOD = NTYP(IEQ,1)
      C    = 0.D0
      KD   = AMAT4(IEQ+1)
      DO 1 J=AMAT4(IEQ)+1,KD-1
    1 C    = C + AMAT6(J)*UNT(AMAT5(J))
      UTT  = (SMCL(IEQ) - C)/AMAT6(KD)
C
C - - COMPOSANTE TANGENTIELLE (D.L. 2) : FROTTEMENT (CODE 4)
C
      IF (ICOD.EQ.4)  THEN
         NONF = NONF + 1
         GF   = G(NONF)/AMAT6(KD)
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
    2 CONTINUE
C
      END
