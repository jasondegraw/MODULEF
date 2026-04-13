      SUBROUTINE GDP1DR(X,Y,N,G,N1,BE,N2,NAR,N3)
C *************************
C *                       *
C *       MODULE GDP1DR   *
C *       -------------   *
C *************************
C
C  BUT : CALCUL DU SECOND MEMBRE ELEMENTAIRE
C        INTEGRALE SUR GAMA,INTEGRATION NUMERIQUE
C        INTERPOLATION  P1 DROIT
C
C .....................................................................
C
C ----------------------------------------------------------------------
C LES PARAMETRES :
C --------------
C     X(I),Y(I) : COORDONNEES DES POINTS
C     N(1,2,3)  : LONGUEUR DU TABLEAU QUI LE PRECEDE
C     G         : TABLEAU QUI CONTIENS LES VALEURS DE G AUX NOEUDS
C     NAR       : NUMERO DE LA FRONTIERE DE L'ARETE OU 0
C
C ----------------------------------------------------------------------
C PROGRAMMEUR : MARINA VIDRASCU  INRIA
C ---------------------------------------------------------------------
C
      DIMENSION  X(3),Y(3),G(2,3),BE(6),NAR(*),IP(3)
      DATA IP/2,3,1/
C     INITIALISER BE
      DO 1 I = 1,3
           BE(I) = 0
    1 CONTINUE
C  LA FORMULE D INTEGRATION : 2 POINTS LES SOMMETS POIDS = 1/2
      DO 2 I = 1,3
           IF(NAR(I)) 2,2,3
    3      I1     = IP(I)
           DELTA  = SQRT((X(I1)-X(I))**2+(Y(I1)-Y(I))**2)/2.
           BE(I)  = BE(I)+DELTA*G(1,I)
           BE(I1) = BE(I1)+DELTA*G(2,I)
    2 CONTINUE
      END
