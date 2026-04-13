      SUBROUTINE CCMUAD(RAPORT,NTDL,NCODSA,MUA4,DMUA5, L)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P.   CCMUAD
C                      -------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : COMPRIMER LE TABLEAU DMUA5 EN GARDANT LES COEFFICIENTS AU DELA
C ----- DU 1-ER DE CHAQUE LIGNE I I=1,...,NTDL TEL QUE
C       ABS(A(I,J)) >= RAPORT * ABS(A(I,I))
C       DMUA5 PEUT ETRE SYMETRIQUE OU NON
C       VERSION REELLE DOUBLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C RAPORT : COEFFICIENT DONT LE RAPPORT DETERMINE L ELIMINATION OU NON
C NTDL   : ORDRE DE LA MATRICE DMUA5
C NCODSA : CODE STOCKAGE DE LA MATRICE (>0 SYMETRIQUE, 0 DIAGONALE,
C                                       <0 NON SYMETRIQUE)
C MUA4   : MUA4(1)=0 . MUA4(I+1)=ADRESSE DU I-EME COEFFICIENT DIAGONAL
C                                DE LA MATRICE STOCKEE DANS DMUA5
C PARAMETRE D ENTREE ET RESULTAT :
C --------------------------------
C DMUA5  : LA MATRICE AVANT ET APRES COMPRESSION
C
C PARAMETRE RESULTAT :
C --------------------
C L      : NBRE DE COEFFICIENTS DE DMUA5 ELIMINES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA   MAI 1980
C ......................................................................
      DOUBLE PRECISION DMUA5,S,X,Y,DABS
      DIMENSION MUA4(*),DMUA5(*)
C
      L = 0
      J1= 1
C
      IF( NCODSA ) 10 , 100 , 9
C
C     MATRICE SYMETRIQUE
C     ------------------
C
    9       DO 1 I=1,NTDL
            J2 = MUA4(I + 1)
            J3 = J2 - 1
            IF(J1.GT.J3) GOTO 4
            S  = DMUA5(J2) * RAPORT
            S  = DABS(S)
C
C           LES COEFFICIENTS NON DIAGONAUX
C           ------------------------------
C
                 DO 2 J= J1 , J3
                 K = J
                 X = DMUA5(J)
                 IF(DABS(X) .GE. S) GOTO 3
                 L = L + 1
    2            CONTINUE
            GOTO 4
C
    3            DO 5 J = K , J3
                 DMUA5(J - L) = DMUA5(J)
    5            CONTINUE
C
C           LE COEFFICIENT DIAGONAL
C           -----------------------
C
    4       J3            = J2 - L
            DMUA5(J3    ) = DMUA5(J2)
            MUA4 (I  + 1) = J3
            J1            = J2 + 1
    1       CONTINUE
      GOTO 100
C
C     MATRICE NON SYMETRIQUE
C     ----------------------
C
   10       DO 11 I=1,NTDL
            J2 = MUA4(I + 1)
            LL = (J2 - J1) / 2
            J3 = J1 + LL - 1
            IL = 0
            IF(J1 .GT. J3) GOTO 14
C
C           LES COEFFICIENTS NON DIAGONAUX
C           ------------------------------
C
            S = DMUA5(J2) * RAPORT
            S = DABS(S)
                  DO 12 J = J1 , J3
                  K = J
                  X = DMUA5(J)
                  Y = DMUA5(J + LL)
                  IF(DABS(X) .GE. S .OR. DABS(Y) .GE. S) GOTO 13
                  IL = IL + 1
   12             CONTINUE
            GOTO 14
C
   13             DO 15 J = K,J3
                  J1 = J - L - IL
                  DMUA5(J1) = DMUA5(J)
   15             CONTINUE
C
C
            K  = K + LL
            J3 = J3 + LL
            J1 = L + IL + IL
                  DO 16 J = K , J3
                  DMUA5(J-J1) = DMUA5(J)
   16             CONTINUE
C
C           LES COEFFICIENTS DIAGONAUX
C           --------------------------
C
   14       L           = L + IL + IL
            J3          = J2 - L
            DMUA5(J3)   = DMUA5(J2)
            MUA4(I + 1) = J3
            J1          = J2 + 1
   11       CONTINUE
C
  100  RETURN
       END
