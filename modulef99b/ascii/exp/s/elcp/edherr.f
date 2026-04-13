      SUBROUTINE EDHERR (M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT DE PLAQUE TRIAHERR
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR J.VAZEILLES CEBTP JANVIER 1983
C ......................................................................
      DIMENSION M(*),MD(31),XDP(12),XD(13)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/30,0,0,0,200042,3,3,3,0,2,1,1,1,0,1,0,
     +0,0,0,1,1,3,1,23,24,3*1,3*1/
      DATA LD/12/,XDP/0.,0.,1.,0.,0.,1.,0.,0.,1.,0.,0.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('HERR')
      CALL TRCHTA('DEPLACEMENT NORM', MD(16), 4)
      CALL DOMAIL (M,M,MD,XD)
      END
