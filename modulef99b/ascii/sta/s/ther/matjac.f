      SUBROUTINE MATJAC(NDIM,NBPOLY,X,DP,DF)
C /UPDATE ADD NAME=MATJAC,SSI=82121621
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. MATJAC
C                      -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : A PARTIR DES DERIVEES DES POLYNOMES EN UN POINT DE L APPLICATION
C ----- F:ELEMENT DE REFERENCE=>ELEMENT COURANT ET DES COORDONNEES DES
C       POINTS CALCUL DE LA MATRICE JACOBIENNE EN CE POINT
C
C PARAMETRES D ENTREE :
C ---------------------
C NDIM   : DIMENSION DE L ESPACE (2 OU 3)
C NBPOLY : NOMBRE DE POLYNOMES
C X      : X(I,J) J-EME COORDONNEES DU I-EME POINT
C DP     : DERIVEES DES POLYNOMES AU POINT
C
C PARAMETRE RESULTAT :
C --------------------
C DF     : MATRICE JACOBIENNE DE LA TRANSFORMATION
C          DF(I,J) = SOMME DPK/DXI * XKJ
C                    K=1,...,NBPOLY
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : ALAIN PERRONNET LAN189 PARIS ET INRIA   OCTOBRE 1981
C ......................................................................
      DOUBLE PRECISION S,DF(NDIM,NDIM),DP(NDIM,NBPOLY)
      REAL             X(NBPOLY,NDIM)
C
C
           DO 30 J=1,NDIM
                DO 20 I=1,NDIM
                S = 0D0
                     DO 10 K=1,NBPOLY
                     S = S + DP(I,K) * X(K,J)
   10                CONTINUE
                DF(I,J) = S
   20           CONTINUE
   30      CONTINUE
C
      END
