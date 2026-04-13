      SUBROUTINE GAUSPT(R,T,M,N,EPS,IER)
C /UPDATE ADD NAME=GAUSPT,SSI=82121623
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. GAUSPT
C                      ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RESOUDRE UN SYSTEME LINEAIRE A * X = B DE N SECONDS MEMBRES
C ----- PAR LA METHODE DE GAUSS A PIVOT TOTAL
C
C PARAMETRES D ENTREE :
C ---------------------
C M      : ORDRE DE LA MATRICE
C N      : NOMBRE DE SECONDS MEMBRES
C EPS    : PRECISION RELATIVE AU DESSOUS DE LAQUELLE LA MATRICE EST
C          DECLAREE NON INVERSIBLE
C
C PARAMETRE D ENTREE ET RESULTAT :
C ------------------------------
C T      : MATRICE A REELLE DOUBLE PRECISION D ORDRE M * M
C          RANGEE SOUS FORME D UN VECTEUR DE LONGUEUR M * M
C          COLONNE PAR COLONNE
C          EN SORTIE LA MATRICE EST FACTORISEE
C R      : N SECONDS MEMBRES B RANGES PAR COLONNES DE M VALEURS
C          EN SORTIE LES N SOLUTIONS X DE M VALEURS
C
C PARAMETRE DE SORTIE
C ---------------------
C IER    : 0 MATRICE INVERSE CORRECTEMENT CALCULEE
C          NON 0 MATRICE NON INVERSIBLE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C SOUS-PROGRAMME LARGEMENT INSPIRE DU SP IBM DGELG (SSP)
C ......................................................................
      DOUBLE PRECISION R,T,PIV,TB,TOL,PIVI,EPS
      DIMENSION R(*),T(*)
      COMMON / UNITES / LECTEU,IMPRIM,NUNITE(30)
  100 FORMAT (//,' MESSAGE D''ERREUR :',I8)
      IF (M)  23,23,1
C
C     RECHERCHE DU PLUS GRAND ELEMENT DE A
C     ------------------------------------
C
    1 IER=0
      PIV=0.D0
      MM=M*M
      NM=N*M
         DO 3 L=1,MM
         TB=DABS(T(L))
         IF (TB-PIV) 3,3,2
    2    PIV=TB
         I=L
    3    CONTINUE
C
      TOL=EPS*PIV
C
C     A(I) EST ELEMENT PIVOT PIV=ABS(A(I))
C
C     BOUCLE D ELIMINATION
C     ====================
C
      LST=1
      DO 17  K=1,M
C
C     TEST DE SINGULARITE
C
      IF (PIV) 23,23,4
    4 IF (IER) 7,5,7
    5 IF (PIV-TOL) 6,6,7
C
    6 IER=K-1
    7 PIVI=1.D0/T(I)
      J=(I-1)/M
      I=I-J*M-K
      J=J+1-K
C
C     I+K:INDICE LA LIGNE,J+K INDICE LA COLONNE DE PIVOT
C
C     REDUCTION DE LA LIGNE  PIVOT ,REAGENCEMENT DU SECOND MEMBRE
C
         DO 8 L=K,NM,M
         LL=L+I
         TB=PIVI*R(LL)
         R(LL)=R(L)
    8    R(L)=TB
C
C     TEST D ARRET DE L ELIMINATION
C
      IF (K-M)  9,18,18
C
C     REAGENCEMENT DES COLONNES DE A
C
    9 LEND=LST+M-K
      IF (J) 12,12,10
   10 II=J*M
         DO 11 L=LST,LEND
         TB=T(L)
         LL=L+II
         T(L)=T(LL)
         T(LL)=TB
   11    CONTINUE
C
C        REDUCTION DE LA LIGNE DE PIVOT DE A
C
   12    DO 13  L=LST,MM,M
         LL=L+I
         TB=PIVI*T(LL)
         T(LL)=T(L)
         T(L)=TB
   13    CONTINUE
C
C     SAUVEGARDE DE LA PERMUTATION DES COLONNES
C
      T(LST)=J
C
C     REDUCTION ET RECHERCHE DU PIVOT SUIVANT
C
      PIV=0.D0
      LST=LST+1
      J=0
         DO 16 II=LST,LEND
         PIVI=-T(II)
         IST=II+M
         J=J+1
           DO 15  L=IST,MM,M
           LL=L-J
           T(L)=T(L)+PIVI*T(LL)
           TB=DABS(T(L))
           IF (TB-PIV)  15,15,14
   14      PIV=TB
           I=L
   15      CONTINUE
         DO 16 L=K,NM,M
         LL=L+J
         R(LL)=R(LL)+PIVI*R(L)
   16    CONTINUE
C
   17 LST=LST+M
C
C     FIN DE LA BOUCLE D ELIMINATION
C
C     REMONTEE
C     ========
C
   18 IF (M-1)  23,22,19
C
   19 IST=MM+M
      LST=M+1
         DO 21 I=2,M
         II=LST-I
         IST=IST-LST
         L=IST-M
         L=T(L)+0.5D0
           DO 21 J=II,NM,M
           TB=R(J)
           LL=J
              DO 20 K=IST,MM,M
              LL=LL+1
              TB=TB-T(K)*R(LL)
   20         CONTINUE
           K=J+L
           R(J)=R(K)
           R(K)=TB
   21      CONTINUE
C
   22 RETURN
C
C     ERREUR
C
   23 IER=-1
      WRITE (IMPRIM,100) IER
      END
