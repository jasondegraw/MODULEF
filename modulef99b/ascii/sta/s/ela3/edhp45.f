      SUBROUTINE EDHP45(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. EDHP45
C                  -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT HYBRIDE TETR HP45
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : X. DESROCHES LAN 189 PARIS
C ......................................................................
      DIMENSION MD(78),XDP(57),XD(58),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/77,0,0,0,200038,5,15,4,0,3,6,2,1,0,0,
     +0,0,0,0,0,0,0,0,0,0,0,0,
     +0,0,0,0,0,0,0,0,0,0,0,0,
     +3,3,1,1,2,1,3,1,4,1,5,1,6,1,
     +6*1,12*1,3*2,4*1/
      DATA LD/57/,XDP/0.,0.5,0.,0.5,0.5,0.,0.5,0.,0.,0.,0.,0.5,
     +0.,0.5,0.5,0.,0.5,0.,0.5,0.,0.,0.5,0.,0.5,0.,0.,0.5,0.5,
     +0.5,0.,0.,0.5,0.5,0.5,0.,0.5,0.666666,0.,0.333333,0.333333,
     +0.666666,0.,0.,0.333333,0.666666,0.,0.,0.,1.,0.,0.,0.,1.,0.
     +,0.,0.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TETR')
      MD(4) = ICHAR4('HP45')
      CALL TRCHTA('CTRTS NORMALES 1CTRTS NORMALES 2CTRTS NORMALES 3'
     +   //       'DEPLACEMENT EN XDEPLACEMENT EN YDEPLACEMENT EN Z',
     +   MD(16), 24)
      CALL DOMAIL(M,M,MD,XD)
      END
