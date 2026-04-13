      SUBROUTINE DGELG(R,T,M,N,EPS,IER)
C        RESOLUTION DE A*X=B  AVEC B MATRICE
C        R CONTIENT LA MATRICE B PUIS LA MATRICE SOLUTION X
C        T CONTIENT LA MATRICE A
C
      DOUBLE PRECISION R,T,PIV,TB,TOL,PIVI,EPS
      DIMENSION R(*),T(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT (//,' MESSAGE D''ERREUR :',I8)
      IF (M)  23,23,1
C
C        RECHERCHE DU PLUS GRAND ELEMENT DE A
    1 IER=0
      EPS=1.D-07
      PIV=0.D0
      MM=M*M
      NM=N*M
      DO 3 L=1,MM
         TB=DABS(T(L))
      IF (TB-PIV) 3,3,2
    2    PIV=TB
         I=L
    3    CONTINUE
      TOL=EPS*PIV
C        A(I) EST ELEMENT PIVOT PIV=ABS(A(I))
C
C        BOUCLE D ELIMINATION
      LST=1
      DO 17  K=1,M
C
C        TEST DE SINGULARITE
      IF (PIV) 23,23,4
    4 IF (IER) 7,5,7
    5 IF (PIV-TOL) 6,6,7
    6 IER=K-1
    7 PIVI=1.D0/T(I)
      J=(I-1)/M
      I=I-J*M-K
      J=J+1-K
C        I+K:INDICE LA LIGNE,J+K INDICE LA COLONNE DE PIVOT
C
C        REDUCTION DE LA LIGNE  PIVOT ,REAGENCEMENT DU SECOND MEMBRE
      DO 8 L=K,NM,M
         LL=L+I
         TB=PIVI*R(LL)
         R(LL)=R(L)
    8    R(L)=TB
C
C        TEST D ARRET DE L ELIMINATION
      IF (K-M)  9,18,18
C
C        REAGENCEMENT DES COLONNES DE A
    9 LEND=LST+M-K
      IF (J) 12,12,10
   10 II=J*M
      DO 11 L=LST,LEND
         TB=T(L)
         LL=L+II
         T(L)=T(LL)
   11    T(LL)=TB
C        REDUCTION DE LA LIGNE DE PIVOT DE A
   12 DO 13  L=LST,MM,M
         LL=L+I
         TB=PIVI*T(LL)
         T(LL)=T(L)
   13    T(L)=TB
C
C        SAVE COLUMN INTERCHANGE INFORMATION
      T(LST)=J
C
C        REDUCTION ET RECHERCHE DU PIVOT SUIVANT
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
   16    R(LL)=R(LL)+PIVI*R(L)
   17 LST=LST+M
C        FIN DE LA BOUCLE D ELIMINATION
C
C        REMONTEE
C
   18 IF (M-1)  23,22,19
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
   20      TB=TB-T(K)*R(LL)
           K=J+L
           R(J)=R(K)
   21    R(K)=TB
   22 RETURN
C
C        ERREUR
   23 IER=-1
      WRITE (IMPRIM,100) IER
      END
