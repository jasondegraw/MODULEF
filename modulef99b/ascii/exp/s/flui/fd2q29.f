      SUBROUTINE FD2Q29(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. FD2Q29
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT QUAD 2Q29
C ---   QUADRANGLE DROIT Q2 FLUIDE
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION MD(36),XD(27),XDP(26),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/35,0,0,0,100004,4,9,4,0,2,1,1,1,0,0,
     +        0,0,0,0,1,1,1,1,13*1/
      DATA LD,XDP/26, 0.,0., 1.,0., 1.,1., 0.,1., 0.5,0., 1.,0.5,
     +                0.5,1., 0.,0.5,0.5,0.5,
     +                0.,0., 1.,0., 1.,1., 0.,1./
C
      MD( 2) = ICHAR4('FLUI')
      MD( 3) = ICHAR4('QUAD')
      MD( 4) = ICHAR4('2Q29')
      CALL TRCHTA('TEMPERATURE', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
