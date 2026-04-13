      SUBROUTINE EDAQ1C(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. EDAQ1C
C                  -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT QUADAQ1C ELASTIQUE
C ---   QUADRILATERE DE DEGRE 1 AXISYMETRIQUE
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : J. EHREL INRIA
C ......................................................................
      DIMENSION M(*),MD(38),XD(17),XDP(16)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/37,0,0,0,200040,4,
     +           4,4,0,2,2,1,1,0,1,
     +           0,0,0,0,
     +           0,0,0,0,
     +           2,1,1,2,1,1,1,
     +           1,1,1,1,1,1,1,1/
      DATA LD/16/,XDP/
     +0.,0., 1.,0., 1.,1., 0.,1.,
     +0.,0., 1.,0., 1.,1., 0.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('QUAD')
      MD(4) = ICHAR4('AQ1C')
      CALL TRCHTA('DEPLACEMENT RADIDEPLACEMENT AXIA', MD(16), 8)
      CALL DOMAIL(M,M,MD,XD)
      END
