      SUBROUTINE TDAQ1C(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. TDAQ1C
C                  -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT QUADAQ1C THERMIQUE
C ----
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J. ERHEL  SNCF  MAI 80
C ......................................................................
      DIMENSION M(*),MD(31),XD(17),XDP(16)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/30,0,0,0,100040,4,
     +           4,4,0,2,1,1,1,0,1,
     +           0,0,0,0,
     +           1,1,1,1,
     +           1,1,1,1,1,1,1,1/
      DATA LD/16/,XDP/
     +0.,0., 1.,0., 1.,1., 0.,1.,
     +0.,0., 1.,0., 1.,1., 0.,1./
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('QUAD')
      MD(4) = ICHAR4('AQ1C')
      CALL TRCHTA('TEMPERATURE', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
