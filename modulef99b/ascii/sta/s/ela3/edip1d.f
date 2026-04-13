      SUBROUTINE EDIP1D(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. EDVP1D
C                    -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT 
C        VISCOELASTIQUE :  TETR IP1D
C -----
C INITIALISATION DES TABLEAUX MD ET XDP
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C ......................................................................
      DIMENSION M(*),MD(52),XD(25),XX(3,8)
      EQUIVALENCE (LXD,XD(1)),(XD(2),XX(1,1))
C====TABLEAU MD
C--- LONGUEUR DU TABLEAU MD
      MD(1) = 51
C--- NOM DE L'ELEMENT, CODE ET CODE GEOMETRIQUE
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TETR')
      MD(4) = ICHAR4('IP1D')
      MD(5) = 200211
      MD(6) = 5
C--- SON NBRE DE NOEUDS ET DE POINTS
      MD(7) = 4
      MD(8) = 4
C--- NBRE DE TABLEAUX LIES A L'ELEMENT
      MD(9) = 0
C--- DIMENSION DE L'ESPACE ET NBRE D'INCONNUES VARIATIONNELLES.
      MD(10) = 3
      MD(11) = 4
C--- NBRE DE TYPES DE NOEUDS ET DE POINTS
      MD(12) = 1
      MD(13) = 1
C--- CODES NCACAR ET NCOPNP
      MD(14) = 0
      MD(15) = 1
C--- SIGNIFICATION DES INCONNUES VARIATIONNELLES: MD(16;17;18;19)
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN YDEPLACEMENT EN Z'//
     +            'PRESSION HYDRO  ', MD(16), 16)
C--- NBRE D'INCONNUES VARIATIONNELLES DU 1ER TYPE DE NOEUD
      MD(32) = 4
C--- 1ER TYPE DE ND, 1ERE INC VAR: NUMERO ET NBRE DE DL DE L'INC VAR 
      MD(33) = 1
      MD(34) = 1
C--- 1ER TYPE DE ND, 2EME INC VAR: NUMERO ET NBRE DE DL DE L'INC VAR 
      MD(35) = 2
      MD(36) = 1
C--- 1ER TYPE DE ND, 3EME INC VAR: NUMERO ET NBRE DE DL DE L'INC VAR 
      MD(37) = 3
      MD(38) = 1
C--- 1ER TYPE DE ND, 4EME INC VAR: NUMERO ET NBRE DE DL DE L'INC VAR 
      MD(39) = 4
      MD(40) = 1
C--- 1ER TYPE DE ND, 1ERE INC VAR, 1ER DL: NUMERO DE MNEMO DU DL
C     DE L'INC VAR
      MD(41) = 1
C--- 1ER TYPE DE ND, 2EME INC VAR, 1E DL: NUMERO DE MNEMO DU DL DE
C     L'INC VAR
      MD(42) = 1
C--- 1ER TYPE DE ND, 3EME INC VAR, 1E DL: NUMERO DE MNEMO DU DL DE
C     L'INC VAR
      MD(43) = 1
C--- 1ER TYPE DE ND, 4EME INC VAR, 1ER DL: NUMERO DE MNEMO DU DL DE
C     L'INC VAR
      MD(44) = 26
C--- TYPE DES NOEUDS ET DES POINTS
      DO 10 IN=1,4
         MD(44+IN) = 1
 10   CONTINUE
      DO 20 IP=1,4
         MD(48+IP) = 1
 20   CONTINUE
C====TABLEAU XD
C--- LONGUEUR DU TABLEAU XD (XD(1))
      LXD = 24
C--- COORDONNEES NOEUD 1 SUR L'ELEMENT DE REFERENCE
      XX(1,1) = 0.
      XX(2,1) = 0.
      XX(3,1) = 0.
C--- COORDONNEES NOEUD 2 SUR L'ELEMENT DE REFERENCE
      XX(1,2) = 1.
      XX(2,2) = 0.
      XX(3,2) = 0.
C--- COORDONNEES NOEUD 3 SUR L'ELEMENT DE REFERENCE
      XX(1,3) = 0.
      XX(2,3) = 1.
      XX(3,3) = 0.
C--- COORDONNEES NOEUD 4 SUR L'ELEMENT DE REFERENCE
      XX(1,4) = 0.
      XX(2,4) = 0.
      XX(3,4) = 1.
C--- COORDONNEES POINT 1 SUR L'ELEMENT DE REFERENCE
      XX(1,5) = 0.
      XX(2,5) = 0.
      XX(3,5) = 0.
C--- COORDONNEES POINT 2 SUR L'ELEMENT DE REFERENCE
      XX(1,6) = 1.
      XX(2,6) = 0.
      XX(3,6) = 0.
C--- COORDONNEES POINT 3 SUR L'ELEMENT DE REFERENCE
      XX(1,7) = 0.
      XX(2,7) = 1.
      XX(3,7) = 0.
C--- COORDONNEES POINT 4 SUR L'ELEMENT DE REFERENCE
      XX(1,8) = 0.
      XX(2,8) = 0.
      XX(3,8) = 1.

      CALL DOMAIL(M,M,MD,XD)
      END
