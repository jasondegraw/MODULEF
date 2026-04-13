      SUBROUTINE ITER2D (IND,A,TN,PSI,NP,OMEGA,NDSM,
     +                  NFAMAT,X,TOL,NOBST)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    SP ITER2D
C                    --------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C   BUT    EFFECTUER UNE ITERATION
C   ---    DE RELAXATION AVEC PROJECTION
C          VERSION DOUBLE PRECISION
C
C   PARAMETRES D'ENTREE
C   -------------------
C  IND      NO DE COLONNE DES COEFFICIENTS D'UN BLOC DE
C            LIGNES DE LA MATRICE
C   A        COEFFICIENTS D'UN BLOC DE LIGNES DE LA MATRICE
C   TN        SECOND MEMBRE
C   PSI       OBSTACLE
C   NP        ORDRE DE LA MATRICE
C   OMEGA     TABLEAU REEL SIMPLE PRECISION DES NDSM
C             PARAMETRES DE RELAXATION
C   NDSM      NO SECONDS MEMBRES
C   NFAMAT    FICHIER DE LA S.D. AMAT
C
C   PARAMETRES DE SORTIE
C   --------------------
C   TOL       TABLEAU DES NDSM ERREURS RELATIFS
C             A L'ITERATION COURANTE
C   X         VECTEUR SOLUTION A' L'ITERATION COURANTE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C   PROGRAMMEURS        LUCIA DELLA CROCE - GIANNI SACCHI
C                        IST.AN.NUM.   C.N.R.   -PAVIA-
C                      MAI     1981
C ......................................................................
C
      DOUBLE PRECISION A,TN,PSI,X,TOL,OM,OM1,AUS,COEFF,XI,PS,ERR,DEN
     +                 ,FI
      DIMENSION IND(*),A(*),TN(NDSM,*),X(NDSM,*),TOL(*),OMEGA(*)
     +          ,PSI(2,*)
C
      DO 50 NS=1,NDSM
C
      OM=DBLE(OMEGA(NS))
      OM1=1.D+0 - OM
      ERR=0.D+0
      DEN=0.D+0
C
C     BOUCLE SUR LES BLOCS A' LIRE
C     ----------------------------
C
      NRT=0
    5 READ(NFAMAT) NR,IUR,L1,(IND(I),I=1,L1),L2,(A(I),I=1,L1)
      NRT=NRT+1
      IPR=IUR-NR+1
      NC=1
C
C     BOUCLE SUR LES LIGNES DU BLOC LU
C     ---------------------------------
C
      DO 40 I=IPR,IUR
      AUS=X(NS,I)
      X(NS,I)=TN(NS,I)
      LE=IND(NC)
C
C     BOUCLE SUR LES COEFFICIENTS DE LA LIGNE I
C     -----------------------------------------
C
      DO 30 KK=1,LE
      J=IND(NC+KK)
      IF( J-I ) 20,10,20
   10 COEFF=A(NC+KK)
      GO TO 30
   20 X(NS,I)=X(NS,I)-A(NC+KK)*X(NS,J)
   30 CONTINUE
      NC=NC+LE+1
C
C     CALCUL DE LA COMPOSANTE I-EME
C     -----------------------------
C
      X(NS,I)=X(NS,I)/COEFF
      X(NS,I)=X(NS,I)*OM + AUS*OM1
      XI=X(NS,I)
      IF(NOBST-1)31,32,33
   31 FI=PSI(1,I)
      IF(XI.LT.FI)XI=FI
      GO TO 34
   32 PS=PSI(2,I)
      IF(XI.GT.PS)XI=PS
      GO TO 34
   33 FI=PSI(1,I)
      PS=PSI(2,I)
      IF(XI.GT.PS)XI=PS
      IF(XI.LT.FI)XI=FI
   34 ERR=ERR+(AUS-XI)*(AUS-XI)
      DEN=DEN+XI*XI
      X(NS,I)=XI
C
   40 CONTINUE
      IF(IUR.LT.NP) GO TO 5
      TOL(NS)=DSQRT(ERR/DEN)
   50 CONTINUE
C
C     POSITIONEMENT SUR NFAMAT
C     ------------------------
C
      DO 60 NR=1,NRT
      BACKSPACE NFAMAT
   60 CONTINUE
      END
