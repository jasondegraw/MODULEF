      SUBROUTINE FPOINT(NDIM,NBPOLY,X,P,XC)
C /UPDATE ADD NAME=FPOINT,SSI=82121621
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. FPOINT
C                      -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : A PARTIR DES VALEURS DES POLYNOMES EN UN POINT DE L APPLICATION
C ----- F:ELEMENT DE REFERENCE=>ELEMENT COURANT ET DES COORDONNEES DES
C       POINTS,CALCUL DES COORDONNEES XC DE CE POINT SUR L ELEMENT
C       COURANT
C
C PARAMETRES D ENTREE :
C ---------------------
C NDIM   : DIMENSION DE L ESPACE (2 OU 3)
C NBPOLY : NOMBRE DE POLYNOMES
C X      : X(I,J) J-EME COORDONNEES DU I-EME POINT
C P      : POLYNOMES AU POINT DE L ELEMENT DE REFERENCE
C
C PARAMETRE RESULTAT :
C --------------------
C XC     : COORDONNEES DU POINT DANS L ELEMENT COURANT
C          XC(J) = SOMME PK * XKJ
C                    K=1,...,NBPOLY
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : ALAIN PERRONNET LAN189 PARIS ET INRIA   OCTOBRE 1981
C ......................................................................
      DOUBLE PRECISION S,XC(NDIM),P(NBPOLY)
      REAL             X(NBPOLY,NDIM)
C
C
           DO 20 J=1,NDIM
           S = 0D0
                DO 10 K=1,NBPOLY
                S = S + P(K) * X(K,J)
   10           CONTINUE
           XC(J) = S
   20      CONTINUE
C
      END
