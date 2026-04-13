         SUBROUTINE ND7NOE(M,ICHOIX)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. ND7NOE
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIA 7NOE
C ---   TRIANGLE DE RUAS DROIT A 7 NOEUDS ELASTICITE NON LINEAIRE
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C     MD(40) = NPOIN
C     MD(41) = NGAUSS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : M. VIDRASCU
C  .....................................................................
      DIMENSION MD(42),XD(21),XDP(20),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/41,0,0,0,400002,3,7,3,0,2,2,1,1,0,0,0,
     +0,0,0,0,0,0,0,
     +2,1,1,2,1,1,1,1,1,1,1,1,1,1,1,1,1,3,9/
      DATA LD,XDP/20,0.,0.,1.,0.,0.,1.,.5,0.,.5,.5,0.,.5,.333333,
     +        .333333,  0.,0.,1.,0.,0.,1./
C
      MD(2) = ICHAR4('ELNL')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('7NOE')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN Y', MD(16), 8)
      IF (ICHOIX .EQ. 1 .OR. ICHOIX .EQ. 2) THEN
         CALL DOMAIL(M,M,MD,XD)
      ELSE
         CALL CTEINI(M,MD,XD)
      END IF
      END
