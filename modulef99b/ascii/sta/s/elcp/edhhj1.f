      SUBROUTINE EDHHJ1(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L'ELEMENT DE PLAQUE MIXTHHJ1
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PROGRAMMEUR : D.MARINI,LAN-CNR,PAVIA,ET IRIA, JANVIER 1980
C ......................................................................
      DIMENSION M(*),MD(36),XD(19),XDP(18)
      EQUIVALENCE (XD(1),LD), (XD(2),XDP(1))
      DATA MD/35,0,0,0,200032,3,6,3,0,2,1,
     +  2,1,0,0,0,0,0,0,1,1,1,1,1,1,1,
     +  6,3*1,3*2,3*1/
      DATA LD/18/,XDP/0.,0.,1.,0.,0.,1.,0.5,0.,0.5,0.5,
     +  0.,0.5,0.,0.,1.,0.,0.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('MIXT')
      MD(4) = ICHAR4('HHJ1')
      CALL TRCHTA('DEPLAC.  NORMAL.', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
