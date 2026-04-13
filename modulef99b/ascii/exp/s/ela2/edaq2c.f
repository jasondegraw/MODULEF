       SUBROUTINE EDAQ2C(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT QUADAQ2C ELASTIQUE
C ---   AXISYMETRIQUE
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : INRIA   PL GEORGE 1985
C ......................................................................
      DIMENSION MD(46),XD(33),XDP(32),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/45,0,0,0,200046,4,8,8,0,2,2,1,1,0,1,
     +        0,0,0,0,0,0,0,0,
     +        2,1,1,2,1,1,1,16*1/
      DATA LD,XDP/32, 0.,0., 1.,0., 1.,1., 0.,1., 0.5,0., 1.,0.5,
     +                0.5,1., 0.,0.5,
     +                0.,0., 1.,0., 1.,1., 0.,1., 0.5,0., 1.,0.5,
     +                0.5,1., 0.,0.5/
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('QUAD')
      MD(4) = ICHAR4('AQ2C')
      CALL TRCHTA('DEPLACEMENT RADIDEPLACEMENT AXIA', MD(16), 8)
      CALL DOMAIL(M,M,MD,XD)
      END
