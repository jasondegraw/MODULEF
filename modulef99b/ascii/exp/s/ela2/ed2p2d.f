         SUBROUTINE ED2P2D(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIA 2P2D TRIANGLE
C ---   P2 DROIT ELASTICITE
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A. PERRONNET LAN 189 PARIS 6 ET INRIA
C ......................................................................
      DIMENSION MD(41),XD(19),XDP(18),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/40,0,0,0,200002,3,6,3,0,2,2,1,1,0,0,0,
     +   0,0,0,0,0,0,0,   2,1,1,2,1,1,1,1,1,1,1,1,1,1,1,1,1,1/
      DATA LD,XDP/18,0.,0.,1.,0.,0.,1.,0.5,0.,0.5,0.5,0.,0.5,
     +             0.,0.,1.,0.,0.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('2P2D')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN Y', MD(16), 8)
      CALL DOMAIL(M,M,MD,XD)
      END
