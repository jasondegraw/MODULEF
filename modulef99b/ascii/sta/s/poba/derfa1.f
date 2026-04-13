      SUBROUTINE DERFA1(NCOGEL,NBPOLY,K,NPIF,COFADE,N1,N3,POLY,DP,
     +                  DPFACE,NVADPF)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                          S.P. DERFA1
C                          -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL ET STOCKAGE DU TABLEAU DES DERIVEES DES POLYNOMES AUX
C ----- POINTS D INTEGRATION D UNE FACE DE L ELEMENT DE REFERENCE
C
C PARAMETRES D ENTREE :
C ---------------------
C NCOGEL : CODE DE GEOMETRIE DE L ELEMENT (3 TRIANGLE,...)
C NBPOLY : NOMBRE DE POLYNOMES
C K      : NO DE LA FACE TRAITEE
C NPIF   : NOMBRE DE POINTS D INTEGRATION SUR LA FACE
C COFADE : COORDONNEES DES POINTS D INTEGRATION DE LA FACE
C N1     : DEGRE DES POLYNOMES + 1
C N3     : N1 ** 3
C POLY   : POLY(I,J,K) = COEFFICIENT DE X**(I-1) YY**(J-1) DU K-EME
C          POLYNOMES LE 1-ER INDICE CONDENSE LES 2 CI-DESSUS
C DP     : TABLEAU AUXILIAIRE(NDEGRE+1,NDEGRE+1) REEL DOUBLE PRECISION
C
C PARAMETRE RESULTAT :
C --------------------
C DPFACE : DERIVEES DES POLYNOMES AUX POINTS D INTEGRATION DE LA
C          K-EME FACE
C NVADPF : NOMBRE DE VARIABLES DE DPFACE POUR CETTE FACE K
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : ALAIN PERRONNET LAN189 PARIS ET INRIA  OCTOBRE 1981
C ......................................................................
      DOUBLE PRECISION DPFACE(3,NBPOLY,NPIF),COFADE(2,NPIF),S,
     +              X(3),XX(3),ALFA(3,3),POLY(N3,NBPOLY),DP(*)
C
           DO 100 L=1,NPIF
C
C          RECHERCHE DES COEFFICIENTS DE PARAMETRAGE DE G
C          PAR RAPPORT A F (G = F RESTREINTE A LA FACE)
C          ==============================================
C
           CALL GFACE(3,NCOGEL,K,ALFA)
C
C          CALCUL DES COORDONNEES DES POINTS SUR LA FACE K
C          ===============================================
C
           XX(1) = 1D0
           XX(2) = COFADE(1,L)
           XX(3) = COFADE(2,L)
                DO 20 I=1,3
                S = 0D0
                     DO 10 J=1,3
                     S = S + ALFA(I,J) * XX(J)
   10                CONTINUE
                X(I) = S
   20           CONTINUE
C
C          BOUCLE SUR LES POLYNOMES
C          ========================
C
                DO 40 J=1,NBPOLY
C
C               BOUCLE SUR LA DERIVATION
C               ------------------------
C
                     DO 30 I=1,3
                     CALL PN3DDE(I,N1,POLY(1,J),DP)
                     CALL PN3DVA(N1,DP,X(1),X(2),X(3),DPFACE(I,J,L))
   30                CONTINUE
   40           CONTINUE
  100      CONTINUE
C
      NVADPF = 3 * NBPOLY * NPIF
      END
