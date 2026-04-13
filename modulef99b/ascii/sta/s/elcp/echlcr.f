      SUBROUTINE ECHLCR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SURFAC,
     +                  LSURFA,NSIGMA,SIGMA,DSIGMA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DES CONTRAINTES AU
C ----  DEUX POINTS DE GAUSS DE L'ELEMENT DE COQUE DE REVOLUTION
C       SEGM HLCR .
C ----------------------------------------------------------------------
C PARAMETRES : VOIR BROCHURE 95
C -----------
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : S. MEHREZ UNIV. DE NICE ET INRIA OCTOBRE 87
C ......................................................................
      DOUBLE PRECISION SURFAC,DSIGMA(96),X21,XI,CB,DLA(8,7),
     +                 PHI(2,5),BMIX(4),GLAM(4,7),GM(4,7),C1,
     +                 RA,ACOV(3),EPAISS,E(4,4),CNTR(6,7),
     +                 CNTR1(6,8),D,POIDS
      DIMENSION X(2),Y(2),NSIGMA(10),SIGMA(4),SURFAC(4),NPERMU(8)
      COMMON/THELA0/INDV,INDS,INDL,INDP,X21,D(8,8),NWW(890)
      DATA NPERMU/1,5,2,6,3,7,4,8/
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 14  +96*NBREMO
      NSTOC  = -1
      IF ( NOCAL .LE. 1 ) THEN
        NINDI = 1
        LSURFA = 4*NBREMO
        RETURN
      ELSEIF ( INDS .EQ. 0 ) THEN
        X21 = X(2) - X(1)
C               CALCUL DE LA MATRICE D(8,8)
        CALL AZEROD(8,8,1,D)
        DO 5 I = 1,6
         D(I,I) = 1.D0
    5   CONTINUE
        D(7,7) = X21
        D(8,8) = - X21
C
      ENDIF
C
C              CALCUL DU VECTEUR (VALEUR ENTIER) NSIGMA
C
      NSIGMA(1) = 1
      NSIGMA(2) = 10
      NSIGMA(3) = 14
      NSIGMA(4) = 2
      NSIGMA(5) = 2
      NSIGMA(6) = 2
      NSIGMA(7) = NTYTA
      NSIGMA(8) = 6
      NSIGMA(9) = 8
      NSIGMA(10)= 0
C
C            CALCUL DE DSIGMA AU DEUX POINTS
C
      DO 20 I = 1,2
C            LAMBDA ET SES DERIVEES
       CALL INTE2(CB,POIDS,I)
       CALL CALDLA(CB,DLA,X21)
C          -----   COORDONNEES DES DEUX POINTS DE GAUSS -----
C
       XI = CB * X(2) + ( 1.D0 - CB ) * X(1)
       SIGMA(1+2*(I-1)) = XI
       SIGMA(2*I)       = 0.
C           ---- ON RECUPERE LA CARTE  -----
       CALL CARTEF(XI,PHI)
       EPAISS = PHI(1,5)
C            APPEL DE CADGEO GEOMETRIE DIFFEREMTIELLE
       CALL CADGEO(PHI,RA,GLAM,GM,E,SURFAC)
C
C            CALCUL DES VALEURS DE ACOV(1) ET ACOV(3)
      CALL AZEROD(3,1,1,ACOV)
      ACOV(1) = PHI(1,2)**2 + PHI(2,2)**2
      ACOV(3) = PHI(1,1)**2
C
       DO 12 J = 1,7
        CNTR(1,J) = ACOV(1) * EPAISS * (E(1,1)*GLAM(1,J)
     +                + E(1,4)*GLAM(4,J))
        CNTR(2,J) = ACOV(3) * EPAISS *
     +             (E(4,1)*GLAM(1,J) + E(4,4)*GLAM(4,J))
        CNTR(3,J) = DSQRT(ACOV(1) * ACOV(3))* EPAISS *
     +              (E(2,2)*GLAM(2,J) + E(2,3)*GLAM(3,J))
        C1        = ( EPAISS ** 3 )/12.
        CNTR(4,J) = ACOV(1) * C1 * (E(1,1)*GM(1,J) + E(1,4)*GM(4,J))
        CNTR(5,J) = ACOV(3) * C1 *
     +              (E(4,1)*GM(1,J) + E(4,4)*GM(4,J))
        CNTR(6,J) = DSQRT(ACOV(1) * ACOV(3)) * C1 *
     +              (E(2,2)*GM(2,J) + E(2,3)*GM(3,J))
   12  CONTINUE
C                                     T
C             CALCUL DU PRODUIT CNTR * DLA * D
C
       I1 = 48*(I-1)
       CALL ATB0D(6,7,8,CNTR,DLA,CNTR1)
       CALL AB0D(6,8,8,CNTR1,D,CNTR1)
       DO 15 K = 1,8
        K1 = NPERMU(K)
        DO 13 L = 1,6
         DSIGMA(L+I1+6*(K1-1)) = CNTR1(L,K)
   13   CONTINUE
   15  CONTINUE
   20 CONTINUE
      END
