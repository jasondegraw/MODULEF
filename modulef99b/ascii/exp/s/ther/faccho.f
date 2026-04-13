      SUBROUTINE FACCHO(A,N,EPS,IER)
C **********************************************************************
C FACTORISATION D'UNE MATRICE A (N*N) SYMETRIQUE DEFINIE POSITIVE
C (DONNEE SOUS LA FORME TRIANGULAIRE SUPERIEURE PAR COLONNE)
C PAR LA DECOMPOSITION DE CHOLESKI (A=TRANSP(T)*T)
C   LE RESULTAT ECRASE LE TABLEAU A
C **********************************************************************
C   IER=0 SI LA FACTORISATION EST CORRECTE
C      =-1 SI IL EXISTE I TEL QUE T(I,I)**2<0
C      =K  SI T(K,K)**2<EPS*A(K,K)
C
      DIMENSION A(*)
      IF (N-1) 12,1,1
    1 IER=0
      II=0
      DO 11 I=1,N
C
C       BOUCLE SUR LES LIGNES I
C
        II=II+I
        IJ=II
        IM1=I-1
        DO 11 J=I,N
C
C         CALCUL DU COEFFICIENT T(I,J)
C
          SOM=0.
          IF (IM1) 2,4,2
    2     DO 3 K=1,IM1
C
C           PRODUIT DES (I-1) PREMIERS TERMES DES COLONNES I ET J
C
            KI=II-K
            KJ=IJ-K
    3       SOM=SOM+A(KI)*A(KJ)
    4     SOM=A(IJ)-SOM
          IF(J-I) 10,5,10
C
C           CALCUL ET TEST DU COEFFICIENT DIAGONAL T(I,I)
C
    5     IF (SOM-ABS(EPS*A(II))) 6,6,9
    6     IF (SOM) 12,12,7
    7     IF (IER) 8,8,9
    8     IER=I
    9     DIAG=SQRT(SOM)
          A(II)=DIAG
          DIAG=1./DIAG
          GOTO 11
C
C           CALCUL DU COEFFICIENT T(I,J),(J>I)
C
   10     A(IJ)=DIAG*SOM
   11     IJ=IJ+J
      RETURN
   12 IER=-1
      END
