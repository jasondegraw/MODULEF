      SUBROUTINE AMA2BD(NCODSA,NTDL,MAT4,MAT5,A,NDSM,X,Y)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. AMA2BD
C                     -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : FAIRE LE PRODUIT D UNE MATRICE A OU SEULS LES NON ZERO SONT
C ----- STOCKES (S.D. AMAT) PAR NDSM VECTEURS X
C       VERSION REELLE DOUBLE PRECISION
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
C NDSM   : NOMBRE DE VECTEURS A MULTIPLIER
C X      : VECTEURS(NDSM,NTDL) A MULTIPLIER PAR A
C
C PARAMETRE RESULTAT :
C --------------------
C Y      : NDSM VECTEURS A * X
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET IRIA  DECEMBRE 1979
C ......................................................................
      DOUBLE PRECISION A,X,Y,S
      DIMENSION A(*),MAT4(*),MAT5(*),X(NDSM,*),Y(NDSM,*)
C
      IF(NCODSA .EQ. 0) GOTO 200
C
C     INITIALISATION A ZERO DE Y
C     --------------------------
C
            DO 1 I=1,NTDL
                 DO 21 K = 1,NDSM
                 Y(K,I) = 0.D0
   21            CONTINUE
    1       CONTINUE
C
C     AIGUILLAGE SELON LE TYPE DE LA MATRICE A
C     ----------------------------------------
C
      IF(NCODSA) 100,200,300
C
C     MATRICE SYMETRIQUE
C     ------------------
C
  300 J1 = 1
            DO 2 I=1,NTDL
            J2=MAT4(I+1) - 1
            IF(J1.GT.J2) GOTO 4
                 DO 3 J=J1,J2
                 NOCOL = MAT5(J)
                      DO 22 K = 1 , NDSM
                      Y(K,I)     = Y(K,I)     + X(K,NOCOL) * A(J)
                      Y(K,NOCOL) = Y(K,NOCOL) + X(K,I)     * A(J)
   22                 CONTINUE
    3            CONTINUE
C
C           LE COEFFICIENT DIAGONAL
C
    4       J2 = J2 + 1
                 DO 23 K = 1 , NDSM
                 Y(K,I) = Y(K,I) + X(K,I) * A(J2)
   23            CONTINUE
            J1 = J2 + 1
    2       CONTINUE
      GOTO 400
C
C     MATRICE DIAGONALE
C     -----------------
C
  200       DO 201 I=1,NTDL
                 DO 202 K = 1 , NDSM
                 Y(K,I) = X(K,I) * A(I)
  202            CONTINUE
  201       CONTINUE
      GOTO 400
C
C     MATRICE NON SYMETRIQUE
C     ----------------------
C
  100 J1 = 1
            DO 101 I=1,NTDL
            J2 = MAT4(I+1)
                 DO 103 K = 1 , NDSM
                 S = 0.D0
                      DO 102 J=J1,J2
                      NOCOL = MAT5(J)
                      S     = S + X(K,NOCOL) * A(J)
  102                 CONTINUE
                 Y(K,I) = S
  103            CONTINUE
            J1 = J2 + 1
  101       CONTINUE
C
  400 RETURN
      END
