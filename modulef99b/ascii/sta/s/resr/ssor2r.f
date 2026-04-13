      SUBROUTINE SSOR2R(NIVO,OMEGA,NTDL,R,MAT4,MAT5,A,Z)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. SSOR2R
C                    -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CE SP DESCEND LE SYSTEME TRIANGULAIRE INFERIEUR:
C ----- (1/(2-OMEGA)*(1/OMEGA  D + E)) (Z)=(R)
C       EFFECTUE LE PRODUIT:
C       (Z) = (1/OMEGA) D (Z)
C       REMONTE LE SYSTEME TRG SUPERIEUR:
C       (1/OMEGA  D +TE ) (Z) = (Z)
C       POUR LA DECOMPOSITION  A = D + E + TE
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
C   OMEGA   : PARAMETRE DE RELAXATION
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
C   PROGRAMMEUR : X.DESROCHES  LABO ANALYSE NUMERIQUE PARIS 15/10/79
C                 A.PERRONNET  LABO ANALYSE NUMERIQUE PARIS DECEMBRE 79
C ......................................................................
      DOUBLE PRECISION OMEG0,OMEG1,OMEG2,OMEG3,S
      DIMENSION MAT4(*),MAT5(*),A(*),Z(*),R(*)
C
      IF(NIVO.EQ.3.OR.NIVO.EQ.4.OR.NIVO.EQ.6) GO TO 50
C
      OMEG0 = OMEGA
      OMEG1 = 2.D0-OMEG0
      OMEG2 = OMEG0*OMEG1
      OMEG3 = 1.D0 / OMEG0
C
C     LA DESCENTE  ( D / OMEGA + E ) / (2-OMEGA) * (Z) = (R)
C     ------------------------------------------------------
C
            DO 1 I=1,NTDL
C           REPERAGE DES COEFFICIENTS NON NULS DE LA I-EME LIGNE
            K1=MAT4(I)+1
            K2=MAT4(I+1)-1
C           TEST SUR LE NOMBRE DE COEFFICIENTS NON NULS
            IF(K2-K1) 7,8,8
C
C           SEUL LE COEFFICIENT DIAGONAL EST NON NUL:CALCUL DE Z(I)
    7       Z(I)=(OMEG2*R(I))/A(K2+1)
            GO TO 1
C
C           AU MOINS 1 COEFFICIENT NON DIAGONAL EST NON NUL
    8       S= 0.D0
                DO 2 K=K1,K2
C               NO DE COLONNE DU (OU DES) COEFFICIENTS NON NULS
                ICOL=MAT5(K)
                S=S + DBLE(A(K)) * Z(ICOL)
    2           CONTINUE
            Z(I)= OMEG0 * (OMEG1 * R(I) - S) / A(K2 + 1)
    1       CONTINUE
C
C           (Z) = D / OMEGA * (R)
C           ---------------------
C
   50       IF(NIVO.EQ.2.OR.NIVO.EQ.4.OR.NIVO.EQ.7) GO TO 51
            IF(NIVO.NE.3) GO TO 52
            DO 3 I=1,NTDL
            J=MAT4(I+1)
            Z(I)=OMEG3*A(J)*R(I)
    3       CONTINUE
      GOTO 100
C
C     (Z) = ( D / OMEGA ) (R)
C     -----------------------
C
   52       DO 4 I=1,NTDL
            J=MAT4(I+1)
            Z(I)=OMEG3*A(J)*Z(I)
    4       CONTINUE
C
C     (R) = (D / OMEGA + TE) * (Z)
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
           DO 15 ICOL = 1,NTDL
           I = I - 1
           K1 = MAT4(I) + 1
           S  = Z(I) * OMEG0 / A(K2)
           Z(I) = S
           IF(K1.GE.K2) GOTO 17
           K2 = K2 - 1
                DO 16 K = K1 , K2
                J = MAT5(K)
                Z(J) = Z(J) - A(K) * S
   16           CONTINUE
   17      K2 = K1 - 1
   15      CONTINUE
C
  100 RETURN
      END
