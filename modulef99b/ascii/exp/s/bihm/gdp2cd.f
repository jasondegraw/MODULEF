      SUBROUTINE GDP2CD(X,Y,N,G,N1,BE,N2,NAR,N3)
C *************************
C *                       *
C *       MODULE GDP2CD   *
C *       -------------   *
C *************************
C
C  BUT : CALCUL DU SECOND MEMBRE ELEMENTAIRE
C        INTEGRALE SUR GAMA,INTEGRATION NUMERIQUE
C        INTERPOLATION  P2 ISOPARAMETRIQUE
C
C .....................................................................
C PROGRAMMEUR : MARINA VIDRASCU INRIA
C
C ----------------------------------------------------------------------
C     LES PARAMMETRES :
C     ---------------
C     X(I),Y(I) : COORDONNEES DES POINTS
C     N(1,2,3)  : LONGUEUR DU TABLEAU QUI LE PRECEDE
C     G         : TABLEAU QUI CONTIENS LES VALEURS DE G AUX NOEUDS
C     NAR       : NUMERO DE LA FRONTIERE DE L'ARETE OU 0
C
C ----------------------------------------------------------------------
C
      DOUBLE PRECISION BE,G,DELTA,X1,Y1
      DIMENSION  X(6),Y(6),G(3,3),BE(6),NAR(*),DELTA(3),IP(3)
      DATA IP /2,3,1/
C     INITIALISER BE
      DO 1 I = 1,6
           BE(I) = 0.D0
    1 CONTINUE
C LA FORMULE D'INTEGRATION: 3 POINTS:SOMMETS+MILIEU DU COTE
C                           POIDS   :1/6 POUR SOMMETS, 4/6 POUR LE MILIE
      DO 2 I = 1,3
           IF(NAR(I)) 2,2,3
    3      I1       = IP(I)
           X1       = DBLE(-3.*X(I)-X(I1)+4.0*X(I+3))
           Y1       = DBLE(-3.*Y(I)-Y(I1)+4.0*Y(I+3))
           DELTA(1) = DSQRT(X1*X1+Y1*Y1)/6.D0
C
           X1       = DBLE(X(I1)-X(I))
           Y1       = DBLE(Y(I1)-Y(I))
           DELTA(2) = DSQRT(X1*X1+Y1*Y1)/6.D0
C
           X1       = DBLE(3.0*X(I1)+X(I)-4.0*X(I+3))
           Y1       = DBLE(3.0*Y(I1)+Y(I)-4.0*Y(I+3))
           DELTA(3) = DSQRT(X1*X1+Y1*Y1)/6.D0
C
           BE(I)    = BE(I)+DELTA(1)*G(1,I)
           BE(I1)   = BE(I1)+DELTA(3)*G(2,I)
           BE(I+3)  = BE(I+3)+4*DELTA(2)*G(3,I)
    2 CONTINUE
      END
