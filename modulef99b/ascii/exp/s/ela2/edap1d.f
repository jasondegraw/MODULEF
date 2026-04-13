       SUBROUTINE EDAP1D(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. EDAP1D
C                  -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIAAP1D ELASTIQUE
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : D. BERGEZ M. QUET SNEA(P)  PL. GEORGE INRIA
C ......................................................................
      DIMENSION M(*),MD(36),XD(13),XDP(12)
      EQUIVALENCE (XD(1),LD) , (XD(2),XDP(1))
      DATA MD/35,0,0,0,200039,3,
     +           3,3,0,2,2,1,1,0,1,
     +           0,0,0,0,
     +           0,0,0,0,
     +           2,1,1,2,1,1,1,
     +           1,1,1,1,1,1/
      DATA LD/12/,XDP/
     +0.,0.,1.,0.,0.,1.,0.,0.,1.,0.,0.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('AP1D')
      CALL TRCHTA('DEPLACEMENT RADIDEPLACEMENT AXIA', MD(16), 8)
      CALL DOMAIL(M,M,MD,XD)
      END
