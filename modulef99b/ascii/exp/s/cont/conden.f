      SUBROUTINE CONDEN (MUA5,MUA4,LIMLIG,LIMCOL,NTYP,SMCL,
     .                   A1,F1,B1,C1,G1,IC,U2,W)
C
C***********************************************************************
C     BUT : CONDENSATION DE LA MATRICE DE RIGIDITE, PREPARATION DE LA
C           MATRICE REDUITE A1 ET DU SECOND MEMBRE REDUIT F1.
C-----------------------------------------------------------------------
C     PROGRAMMEURS  J.-C. LATIL                                        :
C                   YVES  PINTO  CNRS-LMA, MAI 1990                    :
C-----------------------------------------------------------------------
C
      LOGICAL          CDUNS
      INTEGER          IC(NBNS,2),LIMCOL(NTDL),MUA4(NTDL+1),
     .                 LIMLIG(NTDL),NTYP(NTDL,2)
      REAL             A1(NBNS,NBNS),F1(NBNS),G1(NBNS,NBNS)
      DOUBLE PRECISION B1(NTDL,NBNS),C1(NTDL,NBNS),MUA5(*),
     .                 SMCL(NTDL),SOM,U2(NTDL),VTG,W(NTDL)
      COMMON /CTFPAR/  NTDL,CTFPA1(6),NBNC,CTFPA2(2),NBNS,CTFPA3(4)
      COMMON /CTFLOG/  CTFLO1(2),CDUNS,CTFLO2(12)
      COMMON /CTFEVO/  ITER,CTFEV1(9)
C
      NDSM   = 1
      NIVEAU = 3
C
      IF (ITER.LE.1)  THEN
C
C - - RECUPERATION DES NUMEROS D'EQUATIONS DE CONTACT ET FROTTEMENT
C - - DANS LA PREMIERE COLONNE DU TABLEAU IC(NBNS,2),
C - - CONSTRUCTION DES MATRICES B1=(ACL ET ACC MELANGEES) ET
C - - C1=(TRANSPOSE B1)=(ALC ET ACC MELANGEES),
C - - REALISATION DE LA MATRICE A=(A TILDE) EQUIVALENTE A ALL PAR
C - - BLOCAGE EN CONDITIONS AUX LIMITES DES EQUATIONS DE CONTACT ET
C - - DE FROTTEMENT
C
         NBM = 2*NBNS*NTDL
         CALL VTZERO (NBM,B1)
         CALL VTZERO (NBM,C1)
C
         VTG = 1.D15
         ILC = 0
         DO 3 IEQ=1,NTDL
         IF (NTYP(IEQ,1).GT.1)  THEN
            ILC = ILC+1
            KLC = IEQ
            KD  = MUA4(IEQ+1)
            IC(ILC,1)   = IEQ
            B1(IEQ,ILC) = MUA5(KD)
            MUA5(KD)    = VTG*MUA5(KD)
            DO 1 J=KD-1,MUA4(IEQ)+1,-1
            KLC = KLC-1
    1       B1(KLC,ILC) = MUA5(J)
            IDEC = 0
            DO 2 J=IEQ+1,LIMCOL(IEQ)
            IDEC = IDEC+1
            KLC  = MUA4(J+1)-IDEC
            IF (LIMLIG(J).LE.IEQ)  B1(J,ILC) = MUA5(KLC)
    2       CONTINUE
         END IF
    3    CONTINUE
C
         CALL TRTATA (B1,C1,NBM)
C
C - - COMPLEMENT DU VECTEUR IC(NBNS,2) QUAND CDUNS=.TRUE. , ALORS :
C - - IC(I,1)=IEQ, NUMERO GLOBAL DE L'EQUATION TRAITEE ET
C - - IC(I,2)=  J, NUMERO LOCAL DE L'EQUATION CORRESPONDANTE DU
C - - NOEUD 'VIS A VIS'
C
         IF (CDUNS)  THEN
            DO 5 I=1,NBNS
            IEQS = NTYP(IC(I,1),2)
            IF (IEQS.GT.0)  THEN
               DO 4 J=1,NBNS
               IF (IC(J,1).EQ.IEQS)  THEN
                  IC(I,2) = J
                  GO TO 5
               END IF
    4          CONTINUE
            END IF
    5       CONTINUE
         END IF
C
C - - SEPARATION DE ALC DANS C1 ET ACC DANS G1 : C1 COMPORTE DES LIGNES
C - - DE ZEROS A LA PLACE DES LIGNES DE ACC
C
         DO 6 K=1,NBNS
         K1 = IC(K,1)
         DO 6 J=1,NBNS
         G1(K,J) = SNGL (C1(K1,J))
    6    C1(K1,J) = 0.D0
C
C - - FACTORISATION DE A=(A TILDE) ET RESOLUTION DU SYSTEME A*U2=R
C - - OU R=(R TILDE)
C
         IMPRE  = 0
         EPS    = 1.E-12
         NENTRE = 0
*
         CALL CRMC1D (MUA4,MUA5,NTDL,EPS,NENTRE,IMPRE,MUA5,NRETOU)
         IF (NRETOU.EQ.1)  THEN
            WRITE (IINFO ('I'),'(/''  %% CRMC1D ERREUR : UN PIVOT EST NU
     .L...'')')
            CALL ARRET (207)
         END IF
         CALL DRCR1D (MUA4,MUA5,SMCL,NTDL,NDSM,NIVEAU,U2)
C
C - - CALCUL DE LA MATRICE (INVERSE ALL)*ALC, PLACEE DANS C1, PAR NBNS
C - - RESOLUTIONS J=1,...,NBNS DE (A TILDE)*X=Y OU :
C - - Y EST A CHAQUE FOIS UNE COLONNE J  -C1(K,J) K=1,...,NTDL-  DE ALC
C - - X EST UNE COLONNE  -C1(K,J) K=1,...,NTDL-  DE LA MATRICE CALCULEE
C
         DO 7 J=1,NBNS
         CALL DRCR1D (MUA4,MUA5,C1(1,J),NTDL,NDSM,NIVEAU,C1(1,J))
    7    CONTINUE
C
C - - CALCUL DE LA MATRICE A1=(ACC*)=(ACC-B1*C1) C'EST A DIRE G1-B1*C1
C - - MATRICE CONDENSEE DES EQUATIONS DE CONTACT ET FROTTEMENT SUR
C - - LAQUELLE SE FERA LA RESOLUTION
C
         ILC = 0
         DO 14 IEQ=1,NTDL
         IF (NTYP(IEQ,1).GT.1)  THEN
            CALL VTZERO (2*NBNS,W)
            ILC = ILC+1
            KLC = IEQ
            KD  = MUA4(IEQ+1)
            DO 8 K=1,NBNS
    8       W(K) = W(K) + B1(IEQ,ILC)*C1(IEQ,K)
            DO 10 J=KD-1,MUA4(IEQ)+1,-1
            KLC = KLC-1
            DO 9 K=1,NBNS
    9       W(K) = W(K) + B1(KLC,ILC)*C1(KLC,K)
   10       CONTINUE
            IDEC = 0
            DO 12 J=IEQ+1,LIMCOL(IEQ)
            IDEC = IDEC+1
            KLC  = MUA4(J+1)-IDEC
            IF (LIMLIG(J).LE.IEQ)  THEN
               DO 11 K=1,NBNS
   11          W(K) = W(K) + B1(J,ILC)*C1(J,K)
            END IF
   12       CONTINUE
*
            DO 13 K=1,NBNS
   13       G1(ILC,K) = G1(ILC,K) - SNGL (W(K))
         END IF
   14    CONTINUE
C
      ELSE
C
C - - RESOLUTION DU SYSTEME A*U2 = SMCL OU SMCL = (R TILDE)
C
         CALL DRCR1D (MUA4,MUA5,SMCL,NTDL,NDSM,NIVEAU,U2)
      END IF
C
      CALL TRTATA (G1,A1,NBNS*NBNS)
C
C - - CALCUL DU SECOND MEMBRE (FC*)=(TRANSP(INVER ALL)*ALC)*(R TILDE)
C - - C'EST A DIRE F1=F1-(TRANSPOSE C1)*SMCL
C
      DO 16 J=1,NBNS
      SOM   = 0.D0
      DO 15 I=1,NTDL
   15 SOM   = SOM + C1(I,J)*SMCL(I)
   16 F1(J) = F1(J) - SNGL (SOM)
C
      END
