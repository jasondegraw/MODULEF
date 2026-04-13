      SUBROUTINE PRERES (M,MUA5,MUA4,LIMLIG,LIMCOL,NTYP,SMCL,
     .                   A1,F1,B1,C1,G1,IC,U2,W)
C
C***********************************************************************
C     BUT : PREPARATION DE LA RESOLUTION DU SYSTEME LINEAIRE A1*U3=F1
C           PAR CONDENSATION DES EQUATIONS DE CONTACT ET FROTTEMENT.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1990                 :
C-----------------------------------------------------------------------
C
      INTEGER          IC(NBNS,2),LIMCOL(NTDL),LIMLIG(NTDL),M(*),
     .                 MUA4(NTDL+1),NTYP(NTDL,2)
      REAL             A1(*),F1(NBNS),G1(NBNS)
      DOUBLE PRECISION B1(NTDL,NBNS),C1(NTDL,NBNS),MUA5(*),SMCL(NTDL),
     .                 U2(NTDL),W(NTDL)
      COMMON /CTFPAR/  NTDL,CTFPA1(9),NBNS,CTFPA2(4)
C
C - - INITIALISATION DU SECOND MEMBRE CONDENSE F1(NBNS) ET REALISATION
C - - DU SECOND MEMBRE COMPLET (R TILDE) POUR LA CONDENSATION
C
      ILC = 0
      DO 1 IEQ=1,NTDL
      IF (NTYP(IEQ,1).GT.1)  THEN
         ILC        = ILC+1
         F1(ILC)    = SNGL (SMCL(IEQ))
         SMCL(IEQ)  = 0.D0
      END IF
    1 CONTINUE
C
C - - PREPARATION DES TABLEAUX DE LA RESOLUTION CONDENSEE
C
      CALL CONDEN (MUA5,MUA4,LIMLIG,LIMCOL,NTYP,SMCL,
     .             A1,F1,B1,C1,G1,IC,U2,W)
C
C - - CONSERVATION DU TABLEAU DE LA MATRICE FACTORISEE
C
      CALL ECRMAR (M,MUA5)
C
      END
