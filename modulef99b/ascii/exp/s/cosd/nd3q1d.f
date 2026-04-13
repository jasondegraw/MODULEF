         SUBROUTINE ND3Q1D(M,ICHOIX)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. ND3Q1D
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT HEXA 3Q1D
C ---   HEXAEDRE DROIT Q1 ELASTICITE NON LINEAIRE
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C       MD(54) = NPOINT
C       MD(55) = NGAUSS
C       ICHOIX = 1,2 APPEL A PARTIR DE COMACO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : M. VIDRASCU
C  .....................................................................
      DIMENSION MD(55),XD(49),XDP(48),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/54,0,0,0,400003,7,8,8,0,3,3,1,1,0,1,0,
     +        0,0,0,0,0,0,0,0,0,0,0,
     +        3,1,1,2,1,3,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,8/
      DATA LD,XDP/48,0.,0.,0.,1.,0.,0.,1.,1.,0.,0.,1.,.0,
     +            0.,0.,1.,1.,0.,1.,1.,1.,1.,0.,1.,1.,
     +            0.,0.,0.,1.,0.,0.,1.,1.,0.,0.,1.,.0,
     +            0.,0.,1.,1.,0.,1.,1.,1.,1.,0.,1.,1./
C
      MD(2) = ICHAR4('ELNL')
      MD(3) = ICHAR4('HEXA')
      MD(4) = ICHAR4('3Q1D')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN YDEPLACEMENT EN Z',
     +            MD(16), 12)
      IF (ICHOIX .EQ. 1 .OR. ICHOIX .EQ. 2) THEN
          CALL DOMAIL(M,M,MD,XD)
      ELSE
          CALL CTEINI(M,MD,XD)
      END IF
      END
