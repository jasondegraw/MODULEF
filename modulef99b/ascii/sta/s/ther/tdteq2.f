      SUBROUTINE TDTEQ2 (M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. TDTEQ2
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRI2TEQ2 THERMIQUE
C ---- ( METHODE EQUILIBRE D ORDRE 2 )
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : LEGENDRE LAN 189 PARIS
C ......................................................................
      DIMENSION M(*),MD(32),XD(19),XDP(18)
      EQUIVALENCE (XD(1),LD), (XD(2),XDP(1))
      DATA MD /31,0,0,0,100033,
     +         3,6,3,0,2,1,1,1,0,0,
     +         0,0,0,0,
     +         1,1,1,1,6*1,3*1 /
      DATA LD,XDP /18,
     +          0.211325,0.,0.788675,0.,
     +          0.788675,0.211325,0.211325,0.788675,
     +          0.,0.788675,0.,0.211325,
     +           0.,0., 1.,0., 0.,1. /
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('TRI2')
      MD(4) = ICHAR4('TEQ2')
      CALL TRCHTA('TEMPERATURE', MD(16), 4)
      CALL DOMAIL (M,M,MD,XD)
      END
