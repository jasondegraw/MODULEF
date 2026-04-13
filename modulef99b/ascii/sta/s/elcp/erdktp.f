      SUBROUTINE ERDKTP(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     +                  X,Y,SURFAC,LSURFA,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT   : CALCUL DE LA MATRICE DE RIGIDITE DE L ELEMENT
C ---     DE PLAQUE TRIA-DKTP (DISCRETE KIRCHHOFF TRIANGLE)
C PARAMETRES D'ENTREE  :
C -------------------
C  NOCAL   : NO D'APPEL DU SP  1: INITIALISATION DES CARACTERISTIQUES
C                                 DE LA MATRICE DE RIGIDITE
C                              2: CALCUL DE CETTE MATRICE
C  NMMAST  : NBRE DE MOTS DE LA MATRICE
C  NSTOC   : CODE DE STOCKAGE (ICI 1=SYMMETRIQUE)
C  NTYTA   : TYPE DE LA MATRICE (5  :REELLE DOUBLE PRECISION)
C  NINDI   : NBRE D'INDICES (1)
C  SURFAC  : SURFAC(1) = MODULE DE YOUNG
C            SURFAC(2) = COEFFICIENT DE POISSON
C            SURFAC(3) = EPAISSEUR
C  LSURFA  : NBRE DE MOTS DU TABLEAU SURFAC
C  X ,Y    : ABSCISSE ET ORDONNEE DES SOMMETS DE L'ELEMENT
C PARAMETRE DE SORTIE  :
C -------------------
C  AE   : MATRICE DE RIGIDITE DE L'ELEMENT, STOCKEE DE HAUT EN BAS ET
C         DE LA GAUCHE VERS LA DROITE, SEULE LA PARTIE TRIANGULAIRE
C         SUPERIEURE EST STOCKEE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGAMMEUR  : A. HASSIM INRIA JUILLET 83
C ...................................................................
      DOUBLE PRECISION SURFAC,AE,X23,X31,X12,Y23,Y31,Y12,DELTA,D,
     +       YOUNG,POISON,EPAISS,COEFF,DABS,DXHX(9),DYHX(9),DXHY(9),
     +       DYHY(9),B(3,9),AUX(9,3),AL4,AL5,AL6,P4,P5,P6,Q4,Q5,Q6,T4,
     +       T5,T6,R4,R5,R6,XKSI(3),YNETA(3)
      DIMENSION X(3),Y(3),AE(*),SURFAC(3)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X23,X31,X12,Y23,Y31,Y12,DELTA,
     +              D(6),NWW(994)
      DATA XKSI / .5D0 , .5D0 , 0.D0 / , YNETA / 0.D0 , .5D0 , .5D0 /
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 45*NBREMO
      NSTOC  = 1
      IF(NOCAL-1) 1 , 1 , 2
    1 NINDI  = 1
      LSURFA = 3*NBREMO
      RETURN
    2 IF(INDS) 3 , 3 , 4
    3 X23    = X(2) - X(3)
      Y23    = Y(2) - Y(3)
      X31    = X(3) - X(1)
      Y31    = Y(3) - Y(1)
      X12    = X(1) - X(2)
      Y12    = Y(1) - Y(2)
      DELTA  = X31 * Y12 - X12 * Y31
      INDS   = 2
    4 YOUNG  = SURFAC(1)
      POISON = SURFAC(2)
      EPAISS = SURFAC(3)
      COEFF  = YOUNG*EPAISS**3/(12.D0*(1.D0-POISON**2))
C
C  CALCUL DES LK ,PK ,QK ,TK ,RK
C                 (CF. J.L. BATOZ)
      AL4    = X23**2 + Y23**2
      AL5    = X31**2 + Y31**2
      AL6    = X12**2 + Y12**2
      P4     = - 6.D0 * X23 / AL4
      P5     = - 6.D0 * X31 / AL5
      P6     = - 6.D0 * X12 / AL6
      T4     = - 6.D0 * Y23 / AL4
      T5     = - 6.D0 * Y31 / AL5
      T6     = - 6.D0 * Y12 / AL6
      Q4     = 3.D0 * X23 * Y23 / AL4
      Q5     = 3.D0 * X31 * Y31 / AL5
      Q6     = 3.D0 * X12 * Y12 / AL6
      R4     = 3.D0 * Y23 ** 2 / AL4
      R5     = 3.D0 * Y31 ** 2 / AL5
      R6     = 3.D0 * Y12 ** 2 / AL6
C
C  MATRICE [ D ] (SYMETRIQUE STOKEE SOUS FORME TRIANGULAIRE => D(6))
C             3*3
      D(1) = COEFF / (6.D0 * DELTA)
      D(2) = D(1) * POISON
      D(3) = D(1)
      D(4) = 0.D0
      D(5) = 0.D0
      D(6) = COEFF * ( 1.D0 - POISON ) / (12.D0 * DELTA)
C
C  BOUCLE SUR LES 3 POINTS D'INTEGRATION NUMERIQUES
C   ( MILIEU DES 3 COTES DU TRIANGLE DE REFERENCE )
C
      DO 7 I = 1 , 3
C
C  CALCUL DES MATRICES [DX_HX] , [DY_HX] , [DX_HY] , [DY_HY]
C                           1*9       1*9       1*9       1*9
      DXHX(1) = P6 * ( 1.D0 - 2.D0 * XKSI(I) ) + ( P5 - P6 ) * YNETA(I)
      DXHX(2) = Q6 * ( 1.D0 - 2.D0 * XKSI(I) ) - ( Q5 + Q6 ) * YNETA(I)
      DXHX(3) = -4.D0 + 6.D0 * ( XKSI(I) + YNETA(I) ) +
     +          R6 * ( 1.D0 - 2.D0 * XKSI(I) ) - YNETA(I) * ( R5 + R6 )
      DXHX(4) = - P6 * ( 1.D0 - 2.D0 * XKSI(I) ) + ( P4 + P6 )*YNETA(I)
      DXHX(5) = Q6 * ( 1.D0 - 2.D0 * XKSI(I) ) - ( Q6 - Q4 ) * YNETA(I)
      DXHX(6) = -2.D0 + 6.D0 * XKSI(I) + R6 * ( 1.D0 - 2.D0 * XKSI(I) )
     +        + ( R4 - R6 ) * YNETA(I)
      DXHX(7) = - ( P5 + P4 ) * YNETA(I)
      DXHX(8) =   ( Q4 - Q5 ) * YNETA(I)
      DXHX(9) = - ( R5 - R4 ) * YNETA(I)
C
      DYHX(1) = - P5 * ( 1.D0 - 2.D0 * YNETA(I) ) - ( P6 - P5 )*XKSI(I)
      DYHX(2) = Q5 * ( 1.D0 - 2.D0 * YNETA(I) ) - ( Q5 + Q6 ) * XKSI(I)
      DYHX(3) = - 4.D0 + 6.D0 * ( XKSI(I) + YNETA(I) ) +
     +          R5 * ( 1.D0 - 2.D0 * YNETA(I) ) - XKSI(I) * ( R5 + R6 )
      DYHX(4) =   ( P4 + P6 ) * XKSI(I)
      DYHX(5) =   ( Q4 - Q6 ) * XKSI(I)
      DYHX(6) = - ( R6 - R4 ) * XKSI(I)
      DYHX(7) = P5 * ( 1.D0 - 2.D0 * YNETA(I) ) - ( P4 + P5 ) * XKSI(I)
      DYHX(8) = Q5 * ( 1.D0 - 2.D0 * YNETA(I) ) + ( Q4 - Q5 ) * XKSI(I)
      DYHX(9) = -2.D0 + 6.D0 * YNETA(I) + ( R4 - R5 ) * XKSI(I)
     +        + R5 * ( 1.D0 - 2.D0 * YNETA(I) )
C
      DXHY(1) = T6 * ( 1.D0 - 2.D0 * XKSI(I) ) + ( T5 - T6 ) * YNETA(I)
      DXHY(2) = 1.D0 + R6 * ( 1.D0 - 2.D0 * XKSI(I) )
     +        - ( R5 + R6 ) * YNETA(I)
      DXHY(3) = - Q6 * ( 1.D0 - 2.D0 * XKSI(I) ) + YNETA(I)*( Q5 + Q6 )
      DXHY(4) = - T6 * ( 1.D0 - 2.D0 * XKSI(I) ) + ( T4 + T6 )*YNETA(I)
      DXHY(5) = - 1.D0 + R6 * ( 1.D0 - 2.D0 * XKSI(I) )
     +        + ( R4 - R6 ) * YNETA(I)
      DXHY(6) = - Q6 * ( 1.D0 - 2.D0 * XKSI(I) ) - ( Q4 - Q6 )*YNETA(I)
      DXHY(7) = - ( T4 + T5 ) * YNETA(I)
      DXHY(8) =   ( R4 - R5 ) * YNETA(I)
      DXHY(9) = - ( Q4 - Q5 ) * YNETA(I)
C
      DYHY(1) = - T5 * ( 1.D0 - 2.D0 * YNETA(I) ) - ( T6 - T5 )*XKSI(I)
      DYHY(2) = 1.D0 + R5 * ( 1.D0 - 2.D0 * YNETA(I) )
     +        - ( R5 + R6 ) * XKSI(I)
      DYHY(3) = - Q5 * ( 1.D0 - 2.D0 * YNETA(I) ) + XKSI(I)*( Q5 + Q6 )
      DYHY(4) =   ( T4 + T6 ) * XKSI(I)
      DYHY(5) =   ( R4 - R6 ) * XKSI(I)
      DYHY(6) = - ( Q4 - Q6 ) * XKSI(I)
      DYHY(7) = T5 * ( 1.D0 - 2.D0 * YNETA(I) ) - ( T4 + T5 )*XKSI(I)
      DYHY(8) = - 1.D0 + R5 * ( 1.D0 - 2.D0 * YNETA(I) )
     +        + ( R4 - R5 ) * XKSI(I)
      DYHY(9) = - Q5 * ( 1.D0 - 2.D0 * YNETA(I) ) - ( Q4 - Q5 )*XKSI(I)
C
C  CALCUL DE LA MATRICE [ B ] (CF. J.L. BATOZ)
C                          3*9
      DO 6  J = 1 , 9
      B(1,J)  =   Y31 * DXHX(J) + Y12 * DYHX(J)
      B(2,J)  = - X31 * DXHY(J) - X12 * DYHY(J)
      B(3,J)  = - X31 * DXHX(J) - X12 * DYHX(J)
     +          + Y31 * DXHY(J) + Y12 * DYHY(J)
    6 CONTINUE
C                                 T
C  CALCUL DU PRODUIT [ AE ] = [ B ] * [ D ] * [ B ]
C                        9*9     9*3     3*3     3*9
C     ( [ AE ] SYMETRIQUE STOKEE SOUS FORME PROFIL => AE(45) )
C
      CALL TABAXD(9,3,B,D,AE,AUX,I)
    7 CONTINUE
      END
