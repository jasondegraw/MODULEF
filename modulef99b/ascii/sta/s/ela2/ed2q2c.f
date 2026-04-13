      SUBROUTINE ED2Q2C(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. ED2Q2C
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT QUAD2Q2C ELASTIQUE
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE  . INRIA .
C ......................................................................
C
      DIMENSION MD(46),XD(33),XDP(32),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/45,0,0,0,200008,4,8,8,0,2,2,1,1,0,1,
     +        0,0,0,0,0,0,0,0,
     +        2,1,1,2,1,1,1,16*1/
      DATA LD,XDP/32, 0.,0., 1.,0., 1.,1., 0.,1., 0.5,0., 1.,0.5,
     +                0.5,1., 0.,0.5,
     +                0.,0., 1.,0., 1.,1., 0.,1., 0.5,0., 1.,0.5,
     +                0.5,1., 0.,0.5/
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('QUAD')
      MD(4) = ICHAR4('2Q2C')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN Y', MD(16), 8)
      CALL DOMAIL(M,M,MD,XD)
      END
