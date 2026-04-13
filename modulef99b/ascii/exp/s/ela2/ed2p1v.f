         SUBROUTINE ED2P1V(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. ED2P1V
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT VISC 2P1D TRIANGLE
C ---   P1 DROIT EN VISCOELASTICITE ( 4 DEGRE DE LIBERTE PAR NOEUD:
C                            2*( PARTIE REELLE+ PARTIE IMAGINAIRE)) 
C                            
C INITIALISATION DES TABLEAUX MD ET XDP :
C ---------------------------------------
C MD     : TABLEAU CONTENANT DANS CET ORDRE
C          NBRE DE MOTS QUI SUIVENT
C          NOM DE LA BIBLIOTHEQUE DE L ELEMENT (ICI 4HELAS)
C          NOM DE L ELEMENT SUR 2 MOTS
C          NO CODE DE SA GEOMETRIE => 1 NOEUD
C                                     2 SEGMENT
C                                     3 TRIANGLE
C                                     4 QUADRANGLE
C                                     5 TETRAEDRE
C                                     6 PENTAEDRE
C                                     7 HEXAEDRE
C                                     8 SUPER-ELEMENT
C          NBRE DE SES NOEUDS
C          NBRE DE SES POINTS
C          NBRE DE TABLEAUX ASSOCIES A CE TYPE D  ELEMENT
C          DIMENSION DE L ESPACE DE L ELEMENT (1,2 OU 3)
C          NBRE D INCONNUES VARIATIONNELLES
C          NBRE DE TYPES DE NOEUDS
C          NBRE DE TYPES DE POINTS
C          NCACAR 1 SI LES POINTS SONT CARACTERISES PAR DES TANGENTES...
C                 0 SINON
C          NCOPNP 1 SI LES NOEUDS ET POINTS COINCIDENT PARTOUT
C                 0 SINON
C          4 MOTS DE 4 CARACTERES PAR INCONNUE VARIATIONNELLE
C                 (SIGNIFICATION(4,I),I=1,NBRE INCONNUES VARIATIONNELLES
C          BOUCLE J DE 1 AU NBRE DE TYPE DE NOEUDS
C                 NINC(J) NBRE D INCONNUES VARIATIONNELLES DU J-EME
C                 TYPE DE NOEUD
C          FIN DE LA BOUCLE J
C          BOUCLE J DE 1 AU NBRE DE TYPE DE NOEUDS
C                 BOUCLE K DE 1 A NINC(J)
C                 NUMERO DE SA K-EME INCONNUE VARIATIONNELLE
C                 NBRE DE SES DEGRES DE LIBERTE NBDL(K)
C                 FIN BOUCLE K
C          FIN BOUCLE J
C
C          BOUCLE J DE 1 AU NBRE DE TYPE DE NOEUDS
C                 BOUCLE K DE 1 A NINC(J)
C                        BOUCLE L DE 1 A NBDL(K)
C                        NO DU MNEMONIQUE ASSOCIE A CHAQUE DEGRE DE
C                        LIBERTE
C                       (1 :VN  ,2 :DX  ,3 :DY  ,4 :DZ  ,5 :DTG ,6 :DN
C                        7 :DDXX,8 :DDYY,9 :DDZZ,10:DDXY,11:DDYZ,12:DDZX
C                        13:DDTG,14:DDNN,15:DDTN,...)
C                        FIN BOUCLE L
C                 FIN BOUCLE K
C          FIN BOUCLE J
C
C          SI NCACAR=0 ALLER EN (1)
C          NBRE DE MNEMONIQUES ASSOCIES A CHAQUE TYPE DE POINT
C          BOUCLE I  SUR LES TYPES DE POINT
C                 BOUCLE J  SUR LES MNEMONIQUES ASSOCIES A CHAQUE POINT
C                 NO DU MNEMONIQUE (CF CI-DESSUS)
C                 FIN BOUCLE J
C          FIN BOUCLE I
C
C   (1)    BOUCLE I SUR LES NOEUDS DE L ELEMENT
C          NO DU TYPE DU I-EME NOEUD
C          FIN BOUCLE I
C
C          BOUCLE I SUR LES POINTS DE L ELEMENT
C          NO DU TYPE DU I-EME POINT
C          FIN BOUCLE I
C
C          SI LE NBRE DE TABLEAUX ASSOCIES EST NUL FIN DE MD
C          BOUCLE I SUR LE NBRE DE SES TABLEAUX ASSOCIES
C          NO DE SON TYPE (1:ENTIER,2:REEL,3,:LOGIQUE,4:CARACTERES,
C                          5:REEL DOUBLE,6:COMPLEXE)
C          NBRE DE SES INDICES
C                 BOUCLE J DE 1 AU NBRE DE SES INDICES
C                 VALEUR MAXIMALE DU J-EME INDICE
C                 FIN BOUCLE J
C          FIN BOUCLE I
C
C LD       NBRE DE MOTS QUI SUIVENT
C XDP      TABLEAU DES COORDONNEES DE CHAQUE NOEUD PUIS POINT
C          BOUCLE I SUR LES NOEUDS DE L ELEMENT
C          COORDONNEES DU I-EME NOEUD
C          FIN BOUCLE I
C          BOUCLE I SUR LES POINTS DE L ELEMENT
C          COORDONNEES DU I-EME POINT
C          FIN BOUCLE I
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR :NADIA LABED PARIS 6 1992
C ......................................................................
C
      DIMENSION MD(50),XD(13),XDP(12),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/49,0,0,0,200073,3,3,3,0,2,4,1,1,0,1,
     +     0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     +     4,1,1,2,1,3,1,4,1,
     +     1,1,1,1,1,1,1,1,1,1/
      DATA LD,XDP/12,0.,0.,1.,0.,0.,1.,0.,0.,1.,0.,0.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('2P1V')
      CALL TRCHTA('DEPLA REEL EN X DEPLA IMAGI EN XDEPLA REEL EN Y DEPLA
     & IMAGI EN Y', MD(16), 16)
      CALL DOMAIL(M,M,MD,XD)
      END
