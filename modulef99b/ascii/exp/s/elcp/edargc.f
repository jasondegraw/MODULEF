      SUBROUTINE EDARGC(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT DE COQUE TRIAARGC
C ----
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR A.HASSIM INRIA SEPTEMBRE 1982
C ......................................................................
      DIMENSION M(*),MD(71),XD(19),XDP(18)
      EQUIVALENCE (XD(1),LD), (XD(2),XDP(1))
      DATA MD/70,0,0,0,200049,3,6,3,0,2,3,2,1,0,0,
     +     0,0,0,0, 0,0,0,0,
     +     0,0,0,0, 3,3, 1,6,2,6,3,6, 1,1,2,1,3,1,
     +     1,2,3,7,8,10, 1,2,3,7,8,10, 1,2,3,7,8,10, 6, 6, 6,
     +     3*1, 3*2, 3*1 /
      DATA LD/18/,XDP/0.,0.,1.,0.,0.,1.,0.5,0.,0.5,0.5,
     +0.,0.5,0.,0.,1.,0.,0.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('ARGC')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN YDEPLACEMENT EN Z',
     +   MD(16), 12)
      CALL DOMAIL(M,M,MD,XD)
      END
