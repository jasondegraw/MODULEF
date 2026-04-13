      SUBROUTINE AMATBC(NCODSA,NTDL,MAT4,MAT5,A,X,Y)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. AMATBC
C                     -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : FAIRE LE PRODUIT D UNE MATRICE A OU SEULS LES NON ZERO SONT
C ----- STOCKES (S.D. AMAT) PAR UN VECTEUR X
C       VERSION COMPLEXE
C
C PARAMETRES D ENTREE :
C ---------------------
C NCODSA : MODE DE STOCKAGE DE A 0 DIAGONALE
C                                1 SYMETRIQUE
C                               -1 NON SYMETRIQUE
C NTDL   : ORDRE DE LA MATRICE A
C MAT4   : MAT4(1)=0 MAT4(I+1)=ADRESSE DU COEFFICIENT DIAGONAL DE LA
C          LIGNE I DANS LES TABLEAUX MAT5 ET A
C MAT5   : MAT5(K)=NO DE LA COLONNE DU COEFFICIENT A(K)
C A      : COEFFICIENTS DE LA MATRICE RANGES PAR LIGNE
C          LE COEFFICIENT DIAGONAL EN DERNIER
C X      : VECTEUR(NTDL) A MULTIPLIER PAR A
C
C PARAMETRE RESULTAT :
C --------------------
C Y      : VECTEUR A * X
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : TECHSONIC, TH MAZOYER   MARS 1993
C  D'APRES AMATBD (MARINA VIDRASCU INRIA 1991)
C ......................................................................
      COMPLEX A,X,Y,CPDOT
      DIMENSION A(*),MAT4(*),MAT5(*),X(NTDL),Y(NTDL)
C
      IF(NCODSA .NE. 0) THEN
C
C        INITIALISATION A ZERO DE Y
C        --------------------------
C
         CALL AZEROC(1,1,NTDL,Y)
      END IF
C
C     AIGUILLAGE SELON LE TYPE DE LA MATRICE A
C     ----------------------------------------
C
      IF(NCODSA .GT. 0) THEN
C
C        MATRICE SYMETRIQUE
C        ------------------
C
          DO 2 I = 1,NTDL
             N    = MAT4(I+1)-MAT4(I)
             Y(I) = CPDOT(N,X,MAT5(MAT4(I)+1),A(MAT4(I)+1))
             CALL CPAXPY(N-1,X(I), A(MAT4(I)+1),Y,MAT5(MAT4(I)+1))
   2      CONTINUE
      ELSE IF (NCODSA .EQ. 0) THEN
C
C        MATRICE DIAGONALE
C        -----------------
C
           DO 201 I=1,NTDL
               Y(I) = X(I) * A(I)
  201       CONTINUE
      ELSE IF (NCODSA .LT. 0) THEN
C
C        MATRICE NON SYMETRIQUE
C        ----------------------
C
         DO 101 I = 1,NTDL
             N    = MAT4(I+1)-MAT4(I)
             Y(I) = CPDOT(N,X,MAT5(MAT4(I)+1),A(MAT4(I)+1))
  101    CONTINUE
      END IF
      END
