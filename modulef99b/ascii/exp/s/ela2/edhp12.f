         SUBROUTINE EDHP12(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. EDHP12
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT HYBRIDE TRIA HP12
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : X. DESROCHES LAN 189 PARIS
C ......................................................................
      DIMENSION MD(54),XDP(14),XD(15),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/53,0,0,0,200036,3,4,3,0,2,4,2,1,0,0,
     +0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     +3,1,1,1,2,1,3,1,4,3,6*1,1,1,1,2,3*1/
      DATA LD,XDP/14,0.5,0.,0.5,0.5,0.,0.5,0.33,0.33,0.,0.,
     +1.,0.,0.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('HP12')
      CALL TRCHTA('CTRTS NORMALES 1CTRTS NORMALES 2'
     +   //       'COMPNORMCTRTNORMDEPLACEMENTSTANG', MD(16), 16)
      CALL DOMAIL(M,M,MD,XD)
      END
