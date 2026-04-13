         SUBROUTINE ND2Q1D(M,ICHOIX)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. ND2Q1D
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT QUAD 2Q1D
C ---   QUADRANGLE DROIT Q1 ELASTICITE NON LINEAIRE
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C       MD(38) : NPOINT
C       MD(39) : NGAUSS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : M. VIDRASCU
C  .....................................................................
      DIMENSION MD(40),XD(17),XDP(16),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/39,0,0,0,400001,4,4,4,0,2,2,1,1,0,1,0,
     +0,0,0,0,0,0,0,
     +2,1,1,2,1,1,1,1,1,1,1,1,1,1,1,3,9/
      DATA LD,XDP/16,0.,0.,1.,0.,1.,1.,0.,1.,
     +0.,0.,1.,0.,1.,1.,0.,1./
C
      MD(2) = ICHAR4('ELNL')
      MD(3) = ICHAR4('QUAD')
      MD(4) = ICHAR4('2Q1D')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN Y', MD(16), 8)
      IF (ICHOIX .EQ. 1 .OR. ICHOIX .EQ. 2) THEN
         CALL DOMAIL(M,M,MD,XD)
      ELSE
         CALL CTEINI(M,MD,XD)
      END IF
      END
