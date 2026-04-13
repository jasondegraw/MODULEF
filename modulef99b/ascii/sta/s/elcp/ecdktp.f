      SUBROUTINE ECDKTP(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SURFAC,LSURFA,NSIGMA,SIGMAE,DSIGMA)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DES CONTRAINTES
C  ---     AU BARYCENTRE DE L ELEMENT DE PLAQUE TRIA_DKTP .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES : VOIR BROCHURE 95
C  ----------
C   SURFAC  : SURFAC(1) = MODULE D'YOUNG
C             SURFAC(2) = COEFFICIENT DE POISSON
C             SURFAC(3) = EPAISSEUR
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : A.HASSIM INRIA JUILLET 1983
C ...................................................................
      DOUBLE PRECISION SURFAC,AE,X23,X31,X12,Y23,Y31,Y12,DELTA,D,
     +                 YOUNG,POISON,EPAISS,COEFF,DABS,DXHX(9),DYHX(9),
     +                 DXHY(9),DYHY(9),B(3,9),AL4,AL5,AL6,P4,P5,P6,T4,
     +                 T5,T6,Q4,Q5,Q6,R4,R5,R6,DSIGMA(27),XKSI,YNETA
      DIMENSION X(3),Y(3),AE(1),SURFAC(3),NSIGMA(10),SIGMAE(2)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X23,X31,X12,Y23,Y31,Y12,DELTA,
     +              D(6),NWW(994)
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 12 +27*NBREMO
      NSTOC  = -1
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
    4 CONTINUE
C
C  MATRICE [ D ] (SYMETRIQUE STOKEE SOUS FORME TRIANGULAIRE => D(6))
C             3*3
      YOUNG  = SURFAC(1)
      POISON = SURFAC(2)
      EPAISS = SURFAC(3)
      COEFF  = YOUNG*EPAISS**3/(12.D0*(1.D0-POISON**2))
      D(1) = COEFF
      D(2) = COEFF * POISON
      D(3) = COEFF
      D(4) = 0.D0
      D(5) = 0.D0
      D(6) = COEFF * ( 1.D0 - POISON ) / 2.D0
C
C  CALCUL DES LK ,PK ,TK ,QK ,RK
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
      R4     = 3.D0 * Y23 * Y23 / AL4
      R5     = 3.D0 * Y31 * Y31 / AL5
      R6     = 3.D0 * Y12 * Y12 / AL6
C
      NSIGMA( 1) = 1
      NSIGMA( 2) = 10
      NSIGMA( 3) = 12
      NSIGMA( 4) = 2
      NSIGMA( 5) = 2
      NSIGMA( 6) = 1
      NSIGMA( 7) = NTYTA
      NSIGMA( 8) = 3
      NSIGMA( 9) = 9
      NSIGMA(10) = 0
C  COORDONNEES DU BARYCENTRE
      SIGMAE(1) = ( X(1) + X(2) + X(3) ) / 3.
      SIGMAE(2) = ( Y(1) + Y(2) + Y(3) ) / 3.
C
C  CALCUL DES MATRICES [DX_HX] , [DY_HX] , [DX_HY] , [DY_HY]
C                           1*9       1*9       1*9       1*9
C
      XKSI  = 1.D0 / 3.D0
      YNETA = XKSI
      DXHX(1) = P6 * ( 1.D0 - 2.D0 * XKSI ) + ( P5 - P6 ) * YNETA
      DXHX(2) = Q6 * ( 1.D0 - 2.D0 * XKSI ) - ( Q5 + Q6 ) * YNETA
      DXHX(3) = -4.D0 + 6.D0 * ( XKSI + YNETA ) +
     +          R6 * ( 1.D0 - 2.D0 * XKSI ) - YNETA * ( R5 + R6 )
      DXHX(4) = - P6 * ( 1.D0 - 2.D0 * XKSI ) + ( P4 + P6 )*YNETA
      DXHX(5) = Q6 * ( 1.D0 - 2.D0 * XKSI ) - ( Q6 - Q4 ) * YNETA
      DXHX(6) = -2.D0 + 6.D0 * XKSI + R6 * ( 1.D0 - 2.D0 * XKSI )
     +        + ( R4 - R6 ) * YNETA
      DXHX(7) = - ( P5 + P4 ) * YNETA
      DXHX(8) =   ( Q4 - Q5 ) * YNETA
      DXHX(9) = - ( R5 - R4 ) * YNETA
C
      DYHX(1) = - P5 * ( 1.D0 - 2.D0 * YNETA ) - ( P6 - P5 )*XKSI
      DYHX(2) = Q5 * ( 1.D0 - 2.D0 * YNETA ) - ( Q5 + Q6 ) * XKSI
      DYHX(3) = - 4.D0 + 6.D0 * ( XKSI + YNETA ) +
     +          R5 * ( 1.D0 - 2.D0 * YNETA ) - XKSI * ( R5 + R6 )
      DYHX(4) =   ( P4 + P6 ) * XKSI
      DYHX(5) =   ( Q4 - Q6 ) * XKSI
      DYHX(6) = - ( R6 - R4 ) * XKSI
      DYHX(7) = P5 * ( 1.D0 - 2.D0 * YNETA ) - ( P4 + P5 ) * XKSI
      DYHX(8) = Q5 * ( 1.D0 - 2.D0 * YNETA ) + ( Q4 - Q5 ) * XKSI
      DYHX(9) = -2.D0 + 6.D0 * YNETA + ( R4 - R5 ) * XKSI
     +        + R5 * ( 1.D0 - 2.D0 * YNETA )
C
      DXHY(1) = T6 * ( 1.D0 - 2.D0 * XKSI ) + ( T5 - T6 ) * YNETA
      DXHY(2) = 1.D0 + R6 * ( 1.D0 - 2.D0 * XKSI )
     +        - ( R5 + R6 ) * YNETA
      DXHY(3) = - Q6 * ( 1.D0 - 2.D0 * XKSI ) + YNETA*( Q5 + Q6 )
      DXHY(4) = - T6 * ( 1.D0 - 2.D0 * XKSI ) + ( T4 + T6 )*YNETA
      DXHY(5) = - 1.D0 + R6 * ( 1.D0 - 2.D0 * XKSI )
     +        + ( R4 - R6 ) * YNETA
      DXHY(6) = - Q6 * ( 1.D0 - 2.D0 * XKSI ) - ( Q4 - Q6 )*YNETA
      DXHY(7) = - ( T4 + T5 ) * YNETA
      DXHY(8) =   ( R4 - R5 ) * YNETA
      DXHY(9) = - ( Q4 - Q5 ) * YNETA
C
      DYHY(1) = - T5 * ( 1.D0 - 2.D0 * YNETA ) - ( T6 - T5 )*XKSI
      DYHY(2) = 1.D0 + R5 * ( 1.D0 - 2.D0 * YNETA )
     +        - ( R5 + R6 ) * XKSI
      DYHY(3) = - Q5 * ( 1.D0 - 2.D0 * YNETA ) + XKSI*( Q5 + Q6 )
      DYHY(4) =   ( T4 + T6 ) * XKSI
      DYHY(5) =   ( R4 - R6 ) * XKSI
      DYHY(6) = - ( Q4 - Q6 ) * XKSI
      DYHY(7) = T5 * ( 1.D0 - 2.D0 * YNETA ) - ( T4 + T5 )*XKSI
      DYHY(8) = - 1.D0 + R5 * ( 1.D0 - 2.D0 * YNETA )
     +        + ( R4 - R5 ) * XKSI
      DYHY(9) = - Q5 * ( 1.D0 - 2.D0 * YNETA ) - ( Q4 - Q5 )*XKSI
C
C  CALCUL DE LA MATRICE [ B ] (CF. J.L. BATOZ)
C                          3*9
      Y31SDE  =  Y31 / DELTA
      X31SDE  =  X31 / DELTA
      Y12SDE  =  Y12 / DELTA
      X12SDE  =  X12 / DELTA
      DO 5  J = 1 , 9
      B(1,J)  =   Y31SDE * DXHX(J) + Y12SDE * DYHX(J)
      B(2,J)  = - X31SDE * DXHY(J) - X12SDE * DYHY(J)
      B(3,J)  = - X31SDE * DXHX(J) - X12SDE * DYHX(J)
     +          + Y31SDE * DXHY(J) + Y12SDE * DYHY(J)
    5 CONTINUE
C
C  CALCUL DE DSIGMA ( PASSAGE AU RANGEMENT PAR D.L. )
C
        K      = 1
        DO 6 J = 1 , 9
          DSIGMA( K     ) = D(1) * B(1,J) + D(2) * B(2,J)
          DSIGMA( K + 1 ) = D(2) * B(1,J) + D(3) * B(2,J)
          DSIGMA( K + 2 ) = - D(6) * B(3,J)
          K               = K + 3
    6   CONTINUE
C
      END
