      SUBROUTINE CCAMAD(RAPORT,NTDL,MAT4,MAT5,DMAT6, L)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P.   CCAMAD
C                      -------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : COMPRIMER LE TABLEAU DMAT6 EN GARDANT LES SEULS COEFFICIENTS
C ----- A(I,J) TELS QUE ABS(A(I,J)) >= RAPORT * ABS(A(I,I)) I=1,...,NTDL
C       DMAT6 PEUT ETRE SYMETRIQUE OU NON
C       VERSION REELLE DOUBLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C RAPORT : COEFFICIENT DONT LE RAPPORT DETERMINE L ELIMINATION OU NON
C NTDL   : ORDRE DE LA MATRICE DMAT6
C MAT4   : MAT4(1)=0 . MAT4(I+1)=ADRESSE DANS MAT5 ET DMAT6 DUNT140 C NF
C                                COEFFICIENT DIAGONAL DE LA LIGNE I
C MAT5   : MAT5(K)=NO DE LA COLONNE DU COEFFICIENT DMAT6(K)
C PARAMETRE D ENTREE ET RESULTAT :
C --------------------------------
C DMAT6  : LA MATRICE AVANT ET APRES COMPRESSION
C
C PARAMETRE RESULTAT :
C --------------------
C L      : NBRE DE COEFFICIENTS DE DMAT6 ELIMINES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET IRIA DECEMBRE 1979
C ......................................................................
      DOUBLE PRECISION DMAT6,S,X
      DIMENSION MAT4(*),MAT5(*),DMAT6(*)
C
      L = 0
      J1= 1
            DO 1 I=1,NTDL
            J2 = MAT4(I + 1)
            S  = DMAT6(J2) * RAPORT
            S  = DABS(S)
            J2 = J2 - 1
            IF(J1.GT.J2) GOTO 4
C
C           LES COEFFICIENTS NON DIAGONAUX
C           ------------------------------
C
                 DO 2 J= J1 , J2
                 X = DMAT6(J)
                 IF(DABS(X) .GE. S) GOTO 3
                 L = L + 1
                 GOTO 2
    3            DMAT6(J-L) = X
                 MAT5 (J-L) = MAT5(J)
    2            CONTINUE
C
C           LE COEFFICIENT DIAGONAL
C           -----------------------
C
    4       J2 = J2 + 1
            DMAT6(J2 - L) = DMAT6(J2)
            MAT5 (J2 - L) = MAT5 (J2)
            MAT4 (I  + 1) = J2 - L
            J1            = J2 + 1
    1       CONTINUE
C
      END
