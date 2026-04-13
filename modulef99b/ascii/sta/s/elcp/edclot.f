      SUBROUTINE EDCLOT(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L'ELEMENT DE PLAQUE TRIACLOT
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMER : C.CHINOSI, LAN-CNR,PAVIA   DECEMBER 1979
C ......................................................................
      DIMENSION M(*),MD(38),XD(19),XDP(18)
      EQUIVALENCE (XD(1),LD), (XD(2),XDP(1))
      DATA MD/37,0,0,0,200033,3,6,3,0,2,1,
     +2,1,0,0,0,0,0,0,1,1,1,3,1,1,1,
     +2,3,6,3*1,3*2,3*1/
      DATA LD/18/,XDP/0.,0.,1.,0.,0.,1.,0.5,0.,0.5,0.5,
     +0.,0.5,0.,0.,1.,0.,0.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('CLOT')
      CALL TRCHTA('DEPLAC.  NORMAL.', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
