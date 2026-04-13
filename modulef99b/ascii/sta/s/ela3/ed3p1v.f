      SUBROUTINE ED3P1V(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. VD3P1D
C                      -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TETR3P1V 
C                         (TETRAEDRE DROIT P1)
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED3P1V OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C VISCOELASTICITE: 6 DEGRES DE LIBERTE PAR NOEUD (2*3COMPOSANTES)
C ---------------  2=(PARTIE REELLE + PARTIE IMAGINAIRE) 
C               NADIA LABED PARIS 6 1992
C ......................................................................
C
      DIMENSION M(*),MD(66),XD(25),XDP(24)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/65,0,0,0,200072,
     +        5,4,4,0,3,6,1,1,0,1,
     +        0,0,0,0,0,0,0,0,0,0,0,0,
     +        0,0,0,0,0,0,0,0,0,0,0,0,
     +        6,1,1,2,1,3,1,4,1,5,1,6,1,
     +        1,1,1,1,1,1,
     +        1,1,1,1,1,1,1,1/
      DATA LD,XDP/24,
     + 0., 0., 0.,  1., 0., 0.,  0., 1., 0.,  0., 0., 1.,
     + 0., 0., 0.,  1., 0., 0.,  0., 1., 0.,  0., 0., 1./
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TETR')
      MD(4) = ICHAR4('3P1V')
      CALL TRCHTA('DEPLA REEL EN X DEPLA IMAGI EN XDEPLA REEL EN Y DEPLA
     + IMAGI EN YDEPLA REEL EN Z DEPLA IMAGI EN Z',
     +   MD(16), 24)
      CALL DOMAIL(M,M,MD,XD)
      END
