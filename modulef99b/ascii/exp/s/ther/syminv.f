       SUBROUTINE SYMINV(A,N,EPS,IER)
C **********************************************************************
C INVERSION D'UNE MATRICE A (N*N) SYMETRIQUE DEFINIE POSITIVE
C (DONNEE SOUS LA FORME TRIANGULAIRE SUPERIEURE PAR COLONNE)
C PAR DECOMPOSITION DE CHOLESKI (A=TRANSP(T)*T)
C   LE RESULTAT ECRASE LE TABLEAU A
C **********************************************************************
C
      DIMENSION A(*)
C
C     FACTORISATION DE LA MATRICE A
C
      CALL FACCHO (A,N,EPS,IER)
      IF (IER) 9,1,1
C
C     INVERSION DE T
C
    1 II=N*(N+1)/2
      IN=II
C
C       BOUCLE SUR LES LIGNES I (I=N,1)
      DO 6 NMIP1=1,N
        DIAG=1./A(II)
        JPRE=N
        NMI=NMIP1-1
        I=N-NMI
        IF (NMI) 5,5,2
    2   IJ=IN
C
C         BOUCLE SUR LES COLONNES J (J=N,I+1)
C
        DO 4 NMJP1=1,NMI
          SOM=0.
          JPRE=JPRE-1
          IK=II
          KJ=IJ
C
C           LIGNE I *COLONNE J -(PRODUIT DES TERMES DIAGONAUX)
C
          DO 3 IKS=I,JPRE
            IK=IK+IKS
            KJ=KJ+1
    3       SOM=SOM+A(IK)*A(KJ)
          A(IJ)=-SOM*DIAG
    4     IJ=IJ-JPRE
    5   A(II)=DIAG
        II=II-JPRE
    6   IN=IN-1
C
C     CALCUL DE L'INVERSE DE A INV(A)=INV(T)*INV(TRANSP(T))
C
      II=0
C
C       BOUCLE SUR LES LIGNES I
C
      DO 8 I=1,N
        II=II+I
        IJ=II
C
C         BOUCLE SUR LES COLONNES J
C
        DO 8 J=I,N
          SOM=0.0
          IK=IJ
          DO 7 K=J,N
            JK=IK+J-I
            SOM=SOM+A(IK)*A(JK)
    7       IK=IK+K
          A(IJ)=SOM
    8     IJ=IJ+J
    9 RETURN
      END
