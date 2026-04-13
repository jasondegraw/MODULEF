         SUBROUTINE TD3Q1D(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. TD3Q1D
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT HEXA3Q1D THERMIQUE
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P.L. GEORGE INRIA
C ......................................................................
      DIMENSION MD(39),XDP(48),XD(49),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/38,0,0,0,100016,7,8,8,0,3,1,1,1,0,1,0,
     +0,0,0,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1/
      DATA LD,XDP/48,0.,0.,0.,1.,0.,0.,1.,1.,0.,0.,1.,0.,
     +0.,0.,1.,1.,0.,1.,1.,1.,1.,0.,1.,1.,
     +0.,0.,0.,1.,0.,0.,1.,1.,0.,0.,1.,0.,
     +0.,0.,1.,1.,0.,1.,1.,1.,1.,0.,1.,1./
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('HEXA')
      MD(4) = ICHAR4('3Q1D')
      CALL TRCHTA('TEMPERATURE', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
