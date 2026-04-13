      SUBROUTINE ITER1R (IND,A,TN,OMEGA,NDSM,NTDL,
     +                 NFAMAT,ERR,X,TOL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    SP  ITER1R
C                    ---------
C  +++++++++++++++++++++++++++++;;++++++++++++++++++++++++++++++++++++++
C   BUT     EFFECTUER UNE ITERATION DE RELAXATION
C   ---     VERSION SIMPLE PRECISION
C
C   PARAMETRES D'ENTREE
C   -------------------
C   IND      NO DE COLONNE DES COEFFICIENTS D'UN BLOC DE
C            LIGNES DE LA MATRICE
C   A        COEFFICIENTS D'UN BLOC DE LIGNES DE LA MATRICE
C   TN       SECOND MEMBRE
C   OMEGA    TABLEAU DES NDSM PARAMETRES DE RELAXATION
C   NDSM     NO SECONDS MEMBRES
C   NTDL     ORDRE DE LA MATRICE
C   NFAMAT   FICHIER DE LA S.D. AMAT
C   ERR      TABLEAU DE TRAVAIL
C
C   PARAMETRES DE SORTIE
C   --------------------
C   TOL      TABLEAU DES NDSM ERREURS RELATIFS
C            A L'ITERATION COURANTE
C   X        SOLUTION A' L'ITERATION COURANTE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEURS        LUCIA DELLA CROCE - GIANNI SACCHI
C                      IST.AN.NUM.  C.N.R.  -PAVIA-
C ......................................................................
C
C                      MAI     1981
C ......................................................................
C
      DIMENSION IND(*),A(*),TN(NDSM,*),X(NDSM,*),TOL(*),OMEGA(*)
C
      DO 50 NS=1,NDSM
C
C      AUS=0.E+0     OPTIM
      OM=OMEGA(NS)
      OM1=1.E+0 - OM
      DEN=0.E+0
      ERR=0.E+0
C
C     BOUCLE SUR LES BLOCS A' LIRE
C     ---------------------------------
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
      IF(J-I)20,10,20
   10 COEFF=A(NC+KK)
      GO TO 30
   20 X(NS,I)=X(NS,I)-A(NC+KK)*X(NS,J)
   30 CONTINUE
      NC=NC+LE+1
C
      X(NS,I)=X(NS,I)/COEFF
      X(NS,I)=OM*X(NS,I)+OM1*AUS
      XI=X(NS,I)
      ERR=ERR+(AUS-XI)*(AUS-XI)
      DEN=DEN+XI*XI
   40 CONTINUE
      IF(IUR.LT.NTDL) GO TO 5
      TOL(NS)=SQRT(ERR/DEN)
   50 CONTINUE
C
C     POSITIONNEMENT SUR NFAMAT
C     --------------------------
C
      DO 60 NR=1,NRT
      BACKSPACE NFAMAT
   60 CONTINUE
C
      END
