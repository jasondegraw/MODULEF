      SUBROUTINE RESOPC (A1,IC,NTYP,TVCU,G,U3,TU3,F1)
C
C***********************************************************************
C     BUT : ALGORITHME DE GAUSS-SEIDEL SURRELAXE PROJETE APPLIQUE A LA
C           RESOLUTION DU SYSTEME LINEAIRE CONDENSE D'UN PROBLEME DE
C           CONTACT AVEC OU SANS FROTTEMENT.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL          CDUNS,NCDUNS
      INTEGER          IC(NBNS,2),NTYP(NTDL,2)
      REAL             A1(NBNS,NBNS),F1(NBNS),TU3(NBNS),U3(NBNS)
      DOUBLE PRECISION G(*),OMEGA,TVCU(NBNC)
      COMMON /CTFPAR/  NTDL,CTFPA1(6),NBNC,CTFPA2(2),NBNS,CTFPA3(4)
      COMMON /CTFRES/  IBID0,CTFRE1(7),OMEGA,CTFRE2(11)
      COMMON /CTFLOG/  CTFLO1(2),CDUNS,CTFLO2(12)
C
      SOMEGA = SNGL (OMEGA)
      NCDUNS = .NOT.CDUNS
      OMEG1  = 1.-SOMEGA
      NONC   = 0
      NONF   = 0
C
C - - PARCOURS DES EQUATIONS :
C - - IEQ EST LE NUMERO D'EQUATION DANS LE SYSTEME CONDENSE,
C - - IC(IEQ,1) EST SON NUMERO DANS LE SYSTEME REDUIT D'ORDRE NTDL.
C
      DO 3 IEQ=1,NBNS
C
      ICOD = NTYP(IC(IEQ,1),1)
      C    = 0.
      DO 1 J=1,NBNS
    1 C   = C+A1(IEQ,J  )*U3(J  )
      C   = C-A1(IEQ,IEQ)*U3(IEQ)
      UTT = (F1(IEQ)-C)/A1(IEQ,IEQ)
C
C - - COMPOSANTE TANGENTIELLE (D.L. 2) : FROTTEMENT (CODE 4)
C
      IF (ICOD.EQ.4)  THEN
         NONF = NONF+1
         IEQS = IC(IEQ,2)
         IF (IEQS.GT.IEQ .OR. NCDUNS)  THEN
            GF   = SNGL (G(NONF))/A1(IEQ,IEQ)
            UTT0 = UTT
            UTT  = UTT-GF
            IF (UTT.LT.0.)  THEN
               UTT = UTT0+GF
               IF (UTT.GT.0.)  UTT = 0.
            END IF
         END IF
         U3(IEQ) = OMEG1*U3(IEQ)+SOMEGA*UTT
      ELSE
         U3(IEQ) = OMEG1*U3(IEQ)+SOMEGA*UTT
C
C - - COMPOSANTE NORMALE (D.L. 1) : CONTACT SYMETRIQUE (CODE 2)
C
         IF (ICOD.EQ.2)  THEN
            NONC = NONC+1
            VL   = SNGL (TVCU(NONC))
            IF (U3(IEQ).GT.VL)  U3(IEQ) = VL
C
C - - COMPOSANTE NORMALE (D.L. 1) : CONTACT DE SOLIDES (CODE 3)
C
         ELSE IF (ICOD.EQ.3)  THEN
            NONC = NONC+1
            VL   = SNGL (TVCU(NONC))
            IEQS = IC(IEQ,2)
            IF (IEQS.GT.IEQ .AND. U3(IEQ).GT.VL)  U3(IEQ) = VL
         END IF
      END IF
C
    3 CONTINUE
C
C - - RETOUR AU U3 INITIAL DANS TU3 (CHANGEMENT DE VARIABLE INVERSE)
C - - POUR LE CALCUL DES DEPLACEMENTS U DANS LE CAS DU CONTACT DE DEUX
C - - SOLIDES DEFORMABLES
C
      CALL TRTATA (U3,TU3,NBNS)
C
      IF (CDUNS)  THEN
         DO 4 I=1,NBNS
         IEQ  = IC(I,1)
         ICOD = NTYP(IEQ,1)
         IF (ICOD.GE.3)  THEN
            IF (IEQ.LT.NTYP(IEQ,2))  TU3(I) = U3(I)-U3(IC(I,2))
         END IF
    4    CONTINUE
      END IF
C
      END
