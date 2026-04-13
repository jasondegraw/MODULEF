      SUBROUTINE ED2P2C(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIA 2P2C TRIANGLE
C ---   P2 COURBE ELASTICITE
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR :DANIELE LEROY IRIA 954 90 20
C ......................................................................
      DIMENSION MD(42),XD(25),XDP(24),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/41,0,0,0,200003,3,6,6,0,2,2,1,1,0,1,
     +   0,0,0,0,0,0,0,0,   2,1,1,2,1,1,1,12*1/
      DATA LD,XDP/24,0.,0.,1.,0.,0.,1.,0.5,0.,0.5,0.5,0.,0.5,
     +   0.,0.,1.,0.,0.,1., 0.5,0.,0.5,0.5,0.,0.5/
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('2P2C')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN Y', MD(16), 8)
      CALL DOMAIL(M,M,MD,XD)
      END
