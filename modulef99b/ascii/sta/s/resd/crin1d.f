       SUBROUTINE CRIN1D(NTDL,MAT4,MAT5,AMAT6E, AMAT6S,NBPIVO)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. CRIN1D
C                     -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : FACTORISATION INCOMPLETE DE CROUT A # L * D * TL
C ----- COEFFICIENTS DE L NON NULS A LA MEME PLACE QUE CEUX DE A
C       D MATRICE DIAGONALE
C       AMAT6E = AMAT6S * T AMAT6S    (ALIAS  A = L * D * TL)
C       LES SEULS COEFFICIENTS NON NULS DES AMAT6 SONT STOCKES
C       VERSION REELLE SIMPLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C NTDL   : ORDRE DE LA MATRICE AMAT6E ET AMAT6S
C MAT4   : MAT4(1) = 0 , MAT4(I+1)= ADRESSE DANS AMAT6 DU I-EME
C                        COEFFICIENT DIAGONAL
C MAT5   : MAT5(K) = NO COLONNE DU K-EME COEFFICIENT DE AMAT6
C AMAT6E : MATRICE INITIALE NON FACTORISEE
C
C PARAMETRE RESULTAT :
C ------------------
C AMAT6S : MATRICE FACTORISEE
C
C ATTENTION : AMAT6E ET AMAT6S PEUVENT ETRE IDENTIQUES A L APPEL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN 189 PARIS ET IRIA  DECEMBRE 1979
C               MODIFIE MARINA VIDRASCU INRIA 1991
C ......................................................................
      DOUBLE PRECISION S,AMAT6E,AMAT6S
      PARAMETER (EPS = 10E-8)
      DIMENSION MAT4(*),MAT5(*),AMAT6E(*),AMAT6S(*)
   14 FORMAT(' PB CRIN1D : LIGNE',I8,' COEFF DIAGONAL=',G13.6,' PIVOT=',
     +G13.6,' =<0'/' LE PIVOT PRECEDENT EST PRIS A LA PLACE')
   16 FORMAT(' ERREUR CRIN1D : NBRE MAX DE PIVOTS INCORRECTS ATTEINT ='
     +       ,I7)
C
      IMPRIM = IINFO('I')
      NBPIMA = NTDL / 10
      NBPIVO   = 0
C
C     BOUCLE SUR LES LIGNES
C     ---------------------
C
      DO 1 I= 1,NTDL
C         S    = 0.  OPTIM
C
C           IL EXISTE DES COEFFICIENTS NON DIAGONAUX SUR LA LIGNE I
C           -------------------------------------------------------
C
C
C           LA BOUCLE SUR CES COEFFICIENTS
C           ------------------------------
C
           DO 4 K = MAT4(I)+1,MAT4(I+1)-1
                 S = 0.D0
C                J NO DE LA COLONNE A TRAITER
                 J  = MAT5(K  )
                 IMIN = MAT4(I)+1
                 JMIN = MAT4(J)+1
C
C                IL EXISTE DES COEFFICIENTS DANS LA LIGNE J
C                ------------------------------------------
C
C                IC NO DU COEFFICIENT COURANT DE LA LIGNE I
C                JC NO DU COEFFICIENT COURANT DE LA LIGNE J
C                IJC NO DE LA COLONNE DU COEFFICIENT IC
C                JJC NO DE LA COLONNE DU COEFFICIENT JC
C
    6            IJC = MAT5(IMIN)
                 JJC = MAT5(JMIN)
                 IF (JJC .LT. J .AND. IJC .LT. J) THEN
                    IF   (IJC .LT. JJC) THEN
                       IMIN = IMIN +1
                       GO TO 6
                    ELSE IF (IJC .GT. JJC) THEN
                       JMIN = JMIN +1
                       GO TO 6
                    ELSE IF (IJC .EQ. JJC) THEN
                       S = S + AMAT6S(JMIN)*AMAT6S(IMIN)*
     &                         AMAT6S(MAT4(IJC+1))
                       IMIN = IMIN +1
                       JMIN = JMIN +1
                       GO TO 6
                    END IF
                 ELSE
C
C                   LE COEFFICIENT L(I,J)
C                   ---------------------
C
                    AMAT6S(K) = (AMAT6E(K) - S) / AMAT6S(MAT4(J+1))
                 END IF
    4            CONTINUE
C
C           LE COEFFICIENT L(I,I)
C           ---------------------
C
            S = 0.
            DO 2 K = MAT4(I)+1 , MAT4(I+1)-1
                 S = S + (AMAT6S(K)**2) * AMAT6S(MAT4(MAT5(K)+1))
  2         CONTINUE
            S = AMAT6E(MAT4(I+1)) - S
            IF ( ABS(S) .GT. EPS*ABS(AMAT6E(MAT4(I+1)))) THEN
C
C              PIVOT CORRECT
C              -------------
C
               AMAT6S(MAT4(I+1)) =  S
            ELSE
C
C              PIVOT INCORRECT.LE PIVOT PRECEDENT EST PRIS A SA PLACE
C              ------------------------------------------------------
C
               NBPIVO = NBPIVO + 1
               WRITE (IMPRIM,14) I,AMAT6E(MAT4(I+1)),S
               IF (NBPIVO .GT. NBPIMA) THEN
                  WRITE (IMPRIM,16) NBPIVO
                  STOP
               END IF
               AMAT6S(MAT4(I+1)) = AMAT6S(MAT4(I))
            END IF
    1    CONTINUE
C
      END
