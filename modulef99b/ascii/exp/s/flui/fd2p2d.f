      SUBROUTINE FD2P2D(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. FD2P2D
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIA 2P2D
C ---   TRIANGLE DROIT P2 FLUIDE
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION MD(39),XDP(18),XD(19),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/38,0,0,0,300001,3,6,3,0,2,2,1,1,0,0,
     +0,0,0,0,0,0,0,0,2,1,1,2,1,1,1,1,1,1,1,1,1,1,1,1/
      DATA LD,XDP/18,
     +0.,0.,1.,0.,0.,1.,0.5,0.,0.5,0.5,0.,0.5,
     +0.,0.,1.,0.,0.,1./
C
      MD( 2) = ICHAR4('FLUI')
      MD( 3) = ICHAR4('TRIA')
      MD( 4) = ICHAR4('2P2D')
      CALL TRCHTA('VITESSE COMP U  VITESSE COMP V  ', MD(16), 8)
      CALL DOMAIL(M,M,MD,XD)
      END
