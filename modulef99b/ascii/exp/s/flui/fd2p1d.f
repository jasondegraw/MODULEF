      SUBROUTINE FD2P1D(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. FD2P1D
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIA 2P1D
C ---   TRIANGLE DROIT P1 FLUIDE
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION MD(29),XDP(12),XD(13),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/28,0,0,0,300001,3,3,3,0,2,1,1,1,0,1,
     +0,0,0,0,1,1,1,1,1,1,1,1,1,1/
      DATA LD,XDP/12,0.,0.,1.,0.,0.,1.,0.,0.,1.,0.,0.,1./
C
      MD( 2) = ICHAR4('FLUI')
      MD( 3) = ICHAR4('TRIA')
      MD( 4) = ICHAR4('2P1D')
      CALL TRCHTA('PRESSION', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
