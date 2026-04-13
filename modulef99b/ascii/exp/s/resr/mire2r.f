      SUBROUTINE MIRE2R(NIVO,NTDL,R,MAT4,MAT5,A,Z)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. MIRE2R
C                    -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CE SP DESCEND LE SYSTEME TRIANGULAIRE INFERIEUR:
C -----                     (( D + E )) (Z) = (R)
C       EFFECTUE LE PRODUIT:
C       (Z) =  ((D))  (Z)
C       REMONTE LE SYSTEME TRIANGULAIRE SUPERIEUR:
C       ((  D + F )) (Z) = (Z)
C       POUR LA DECOMPOSITION  A = D + E + F
C       VERSION REELLE SIMPLE PRECISION
C
C   PARAMETRES D'ENTREE:
C   -------------------
C   NIVO    : OPTION DU SOUS-PROGRAMME :
C             1 : DESCENTE,PRODUIT PAR UNE MATRICE DIAGONALE,REMONTEE
C             2 : DESCENTE SEULEMENT
C             3 : PRODUIT PAR UNE MATRICE DIAGONALE SEULEMENT
C             4 : REMONTEE SEULEMENT
C             5 : DESCENTE ET PRODUIT PAR UNE MATRICE DIAGONALE
C             6 : PRODUIT PAR UNE MATRICE DIAGONALE ET REMONTEE
C             7 : DESCENTE ET REMONTEE
C   NTDL    : ORDRE DU SYSTEME
C   R       : SECOND MEMBRE
C   MAT4    : POINTEUR AMAT4 SUR LES COEFFICIENTS DIAGONAUX
C   MAT5    : POINTEUR AMAT5 SUR LES COLONNES
C   A       : MATRICE STOCKEE SUIVANT LA SD AMAT
C
C    PARAMETRE DE SORTIE:
C    -------------------
C   Z       : VECTEUR SOLUTION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY       LABO ANALYSE NUMERIQUE PARIS OCTOBRE 1980
C ......................................................................
      DOUBLE PRECISION S
      DIMENSION A(*),Z(*),R(*),MAT4(*),MAT5(*)
C
      IF(NIVO.EQ.3.OR.NIVO.EQ.4.OR.NIVO.EQ.6) GO TO 50
C
C
C     LA DESCENTE  ( D  + E ) /  (Z) = (R)
C     ------------------------------------------------------
C
            DO 1 I=1,NTDL
C           REPERAGE DES COEFFICIENTS NON NULS DE LA I-EME LIGNE
            K1=MAT4(I)+1
            K2=MAT4(I+1)
            S= 0.D0
                DO 2 K=K1,K2
C               NO DE COLONNE DU (OU DES) COEFFICIENTS NON NULS
                ICOL=MAT5(K)
                IF(ICOL-I) 20,22,22
   20           S=S + DBLE(A(K)) * Z(ICOL)
    2           CONTINUE
   22       Z(I)= ( R(I) - S) / A(K2 )
    1       CONTINUE
C
C     (Z) = ( D  ) * (R)
C           ---------------------
C
   50       IF(NIVO.EQ.2.OR.NIVO.EQ.4.OR.NIVO.EQ.7) GO TO 51
            IF(NIVO.NE.3) GO TO 52
            DO 3 I=1,NTDL
            J=MAT4(I+1)
            Z(I)=A(J)*R(I)
    3       CONTINUE
      GOTO 100
C
C     (Z) = ( D  ) * (Z)
C     -----------------------
C
   52       DO 4 I=1,NTDL
            J=MAT4(I+1)
            Z(I)=A(J)*Z(I)
    4       CONTINUE
C
C     (R) = (D  + F) * (Z)
C     ----------------------------
C
   51 IF(NIVO.EQ.2.OR.NIVO.EQ.3.OR.NIVO.EQ.5) RETURN
      IF(NIVO.NE.4) GO TO 54
C
C     OPTION 4
C
            DO 5 I=1,NTDL
            Z(I)=R(I)
    5       CONTINUE
C
   54 I = NTDL + 1
      K2= MAT4(I)
           DO 15 I0 = 1,NTDL
           I = I - 1
           K1 = MAT4(I) + 1
           S  = 0.D0
           K3=K2-K1
           IF(K3) 17,17,16
   16      DO 18 K0=1,K3
           K=K2-K0
           J=MAT5(K)
           IF(J-I) 17,17,19
   19      S  =  S + DBLE(A(K)) *Z(J)
   18      CONTINUE
   17      Z(I)=(Z(I)-S)/A(K2)
           K2 = K1 - 1
   15      CONTINUE
C
  100 RETURN
      END
