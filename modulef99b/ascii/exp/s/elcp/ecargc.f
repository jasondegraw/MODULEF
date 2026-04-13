      SUBROUTINE ECARGC(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SURFAC,LSURFA,NSIGMA,SIGMAE,DSIGMA)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DES CONTRAINTES
C  ---     AUX 6 NOEUDS AMONT ET AVAL DE L ELEMENT DE COQUE
C          TRIA_ARGC ( ELEMENT D ARGYRIS ).
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES : VOIR BROCHURE 95
C  ----------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : A. HASSIM INRIA OCT. 1983
C ...................................................................
      DOUBLE PRECISION SURFAC,DSIGMA(3024),X21,X31,Y21,Y31,DELTA,XI,
     +       YI,BG,TDA,CB(18),DL(21,6),PHI(3,11),BMIX(4),GLAM(4,12),
     +       GM(4,12),ACOV(3),BCOV(3),RA,ACON(3),PVEC(3),S1,S2,
     +       AMOAVA(4,12,2),BLOC(4,21),BLOC1(4,21),BLOC2(4,21),
     +       BLOC3(4,21),EPAIS2,D1(15,15)
      DIMENSION X(3),Y(3),NSIGMA(10),SIGMAE(24),SURFAC(2),NPERMU(63)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X21,X31,Y21,Y31,DELTA,
     +              BG(2,3),TDA(21,21),NWW(116)
      DATA NPERMU/1,2,3,4,5,6, 19,20,21,22,23,24, 37,38,39,40,41,42,
     +            55,58,61,       7,8,9,10,11,12, 25,26,27,28,29,30,
     +            43,44,45,46,47,48, 56,59,62,    13,14,15,16,17,18,
     +            31,32,33,34,35,36, 49,50,51,52,53,54, 57,60,63   /
      DATA CB/ 1.D0,0.D0,0.D0 ,  0.D0,1.D0,0.D0 , 0.D0,0.D0,1.D0 ,
     +         .5D0,.5D0,0.D0 ,  0.D0,.5D0,.5D0 , .5D0,0.D0,.5D0 /
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 34 + 3024*NBREMO
      NSTOC  = -1
      IF(NOCAL-1) 1 , 1 , 2
    1 NINDI  = 1
      LSURFA = 2*NBREMO
      RETURN
    2 IF(INDS)3,3,4
    3 X21 = X(2) - X(1)
      X31 = X(3) - X(1)
      Y21 = Y(2) - Y(1)
      Y31 = Y(3) - Y(1)
      DELTA = X21*Y31-X31*Y21
C  CALCUL DE TRANSPOSEE DE [D]*[A] ARGYRIS-BERNADOU (CF. 3.1.22)
      CALL CADAGA(X,Y,1,D1)
    4 CONTINUE
C
      NSIGMA( 1) = 1
      NSIGMA( 2) = 10
      NSIGMA( 3) = 34
      NSIGMA( 4) = 2
      NSIGMA( 5) = 2
      NSIGMA( 6) = 12
      NSIGMA( 7) = NTYTA
      NSIGMA( 8) = 4
      NSIGMA( 9) = 63
      NSIGMA(10) = 0
C  COORDONNEES DES 3 NOEUDS (CONTRAINTES CALCULEES EN AMONT ET AVAL)
      DO 40 I = 1 , 2
      SIGMAE(1 + 12*(I-1)) = X(1)
      SIGMAE(2 + 12*(I-1)) = Y(1)
      SIGMAE(3 + 12*(I-1)) = X(2)
      SIGMAE(4 + 12*(I-1)) = Y(2)
      SIGMAE(5 + 12*(I-1)) = X(3)
      SIGMAE(6 + 12*(I-1)) = Y(3)
      SIGMAE(7 + 12*(I-1)) = ( X(1) + X(2) ) / 2.
      SIGMAE(8 + 12*(I-1)) = ( Y(1) + Y(2) ) / 2.
      SIGMAE(9 + 12*(I-1)) = ( X(2) + X(3) ) / 2.
      SIGMAE(10 + 12*(I-1)) = ( Y(2) + Y(3) ) / 2.
      SIGMAE(11 + 12*(I-1)) = ( X(3) + X(1) ) / 2.
      SIGMAE(12 + 12*(I-1)) = ( Y(3) + Y(1) ) / 2.
   40 CONTINUE
      COEF1  = SURFAC(1) / (1.D0 - SURFAC(2)**2)
      COEF2  = SURFAC(1) / (1.D0 + SURFAC(2))
C
C  CALCUL DE DSIGMA AUX 3 SOMMETS (AMONT ET AVAL).
C
      DO 5 I  = 1 , 6
C  LAMBDA ET SES DERIVEES [ L ; DXL ; DYL ; DXXL ; DXYL ; DYYL ]
      IN = 3 * ( I - 1 ) + 1
      CALL CADLAM(CB(IN),DL,D1,4)
C  ON RECUPERE LA CARTE
      XI = SIGMAE(1 + 2*(I-1))
      YI = SIGMAE(2 + 2*(I-1))
      CALL CARTFI(XI,YI,PHI,INDEP)
      EPAIS2 = PHI(1,11)/2.D0
C  APPEL CALGEO GEOMETRIE DIFFERENTIELLE
      CALL CALGEO(PHI,RA,ACON,BMIX,PVEC,GLAM,GM,ACOV,BCOV)
      DO 6 J = 1 , 12
C  SIGMA(11) AMONT ET AVAL (CF. 6.7.11 M. BERNADOU)
      S1 = GLAM(1,J) + SURFAC(2) * GLAM(4,J)
      S2 = GM(1,J) + SURFAC(2) * GM(4,J) - 2.D0 * (
     +               BMIX(1)*GLAM(1,J) + BMIX(2)*GLAM(3,J) +
     + SURFAC(2) * ( BMIX(3)*GLAM(2,J) + BMIX(4)*GLAM(4,J) )  )
      AMOAVA(1,J,1) = COEF1 * ( S1 - EPAIS2 * S2 )
      AMOAVA(1,J,2) = COEF1 * ( S1 + EPAIS2 * S2 )
C  SIGMA(22) AMONT ET AVAL (CF. 6.7.11 M. BERNADOU)
      S1 = SURFAC(2) * GLAM(1,J) + GLAM(4,J)
      S2 = SURFAC(2) * GM(1,J) + GM(4,J) - 2.D0 * (
     + SURFAC(2) * ( BMIX(1)*GLAM(1,J) + BMIX(2)*GLAM(3,J) ) +
     +               BMIX(3)*GLAM(2,J) + BMIX(4)*GLAM(4,J)  )
      AMOAVA(2,J,1) = COEF1 * ( S1 - EPAIS2 * S2 )
      AMOAVA(2,J,2) = COEF1 * ( S1 + EPAIS2 * S2 )
C  SIGMA(12) AMONT ET AVAL (CF. 6.7.11 M. BERNADOU)
      S1 = ( BCOV(3)/ACOV(3) - BCOV(1)/ACOV(1) ) * GLAM(2,J)
      S2 = GM(2,J) - 2.D0 * ( BMIX(1)*GLAM(2,J) + BMIX(2)*GLAM(4,J) )
      AMOAVA(3,J,1) = COEF2 * DSQRT( ACOV(1)/ACOV(3) ) * (
     +                GLAM(2,J) + EPAIS2 * S1 - EPAIS2 * S2  )
      AMOAVA(3,J,2) = COEF2 * DSQRT( ACOV(1)/ACOV(3) ) * (
     +                GLAM(2,J) - EPAIS2 * S1 + EPAIS2 * S2  )
C  SIGMA(21) AMONT ET AVAL (CF. 6.7.11 M. BERNADOU)
      S1 = ( BCOV(3)/ACOV(3) - BCOV(1)/ACOV(1) ) * GLAM(3,J)
      S2 = GM(3,J) - 2.D0 * ( BMIX(3)*GLAM(1,J) + BMIX(4)*GLAM(3,J) )
      AMOAVA(4,J,1) = COEF2 * DSQRT( ACOV(3)/ACOV(1) ) * (
     +                GLAM(3,J) - EPAIS2 * S1 - EPAIS2 * S2  )
      AMOAVA(4,J,2) = COEF2 * DSQRT( ACOV(3)/ACOV(1) ) * (
     +                GLAM(3,J) + EPAIS2 * S1 + EPAIS2 * S2  )
    6 CONTINUE
C  AMOAVA(4,12,2) * TRANSPOSEE( DL(21,*) ) * TDA(21,21) EN 3 BLOCS
      DO 7 J = 1 , 2
      N1     = 252 * (I-1) + 1512 * (J-1)
      CALL ATB0D(4,3,21,AMOAVA(1,1,J),DL,BLOC)
      CALL AB0D(4,21,21,BLOC,TDA,BLOC1)
      CALL ATB0D(4,3,21,AMOAVA(1,4,J),DL,BLOC)
      CALL AB0D(4,21,21,BLOC,TDA,BLOC2)
      CALL ATB0D(4,6,21,AMOAVA(1,7,J),DL,BLOC)
      CALL AB0D(4,21,21,BLOC,TDA,BLOC3)
C  RANGEMENT PAR INCONNUE VARIATIONNELLE AU RANGEMENT PAR NOEUD
        DO 8 K   = 1,21
        J1       = NPERMU(K     )
        J2       = NPERMU(K + 21)
        J3       = NPERMU(K + 42)
          DO 9 I1 = 1 , 4
          DSIGMA( 4*(J1-1) + I1 + N1 ) = BLOC1(I1,K)
          DSIGMA( 4*(J2-1) + I1 + N1 ) = BLOC2(I1,K)
          DSIGMA( 4*(J3-1) + I1 + N1 ) = BLOC3(I1,K)
    9     CONTINUE
    8   CONTINUE
    7 CONTINUE
C  FIN DE LA BOUCLE SUR LES 3 SOMMETS.
    5 CONTINUE
      END
