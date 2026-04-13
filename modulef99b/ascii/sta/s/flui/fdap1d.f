      SUBROUTINE FDAP1D(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. FDAP1D
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRAX 2P1D
C ---   TRIANGLE DROIT P1 FLUIDE
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     Y. DEPEURSINGE , EPFL , AVRIL 80 .
C ......................................................................
      DIMENSION MD(29),XD(13),XDP(12),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/28,0,0,0,300003,3,3,3,0,2,1,1,1,0,1,0,
     +         0,0,0,1,1,1,1,1,1,1,1,1,1/
      DATA LD,XDP/12,0.,0.,1.,0.,0.,1.,0.,0.,1.,0.,0.,1./
C
      MD( 2) = ICHAR4('FLUI')
      MD( 3) = ICHAR4('TRAX')
      MD( 4) = ICHAR4('2P1D')
      MD(16) = ICHAR4('PSI ')
      MD(17) = ICHAR4('OMEG')
      MD(18) = ICHAR4('A   ')
      MD(19) = ICHAR4('C   ')
      CALL DOMAIL(M,M,MD,XD)
      END
