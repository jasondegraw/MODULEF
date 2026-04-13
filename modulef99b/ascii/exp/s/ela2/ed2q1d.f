         SUBROUTINE ED2Q1D(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. ED2Q1D
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT QUAD 2Q1D
C ---   QUADRANGLE DROIT Q1 ELASTICITE
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR :DANIELE LEROY IRIA 954 90 20
C ......................................................................
C
      DIMENSION MD(38),XD(17),XDP(16),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/37,0,0,0,200006,4,4,4,0,2,2,1,1,0,1,0,
     +   0,0,0,0,0,0,0,
     +   2,1,1,2,1,1,1,1,1,1,1,1,1,1,1/
      DATA LD,XDP/16,0.,0.,1.,0.,1.,1.,0.,1.,
     +   0.,0.,1.,0.,1.,1.,0.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('QUAD')
      MD(4) = ICHAR4('2Q1D')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN Y', MD(16), 8)
      CALL DOMAIL(M,M,MD,XD)
      END
