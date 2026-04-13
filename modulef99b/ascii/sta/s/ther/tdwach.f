         SUBROUTINE TDWACH(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. TDWACH
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT QUADWACH THERMIQUE
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : D. APPRATO UNIVERSITE DE PAU
C ......................................................................
      DIMENSION MD(31),XD(17),XDP(16),M(*)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/30,0,0,0,100038,4,4,4,0,2,1,1,1,0,1,0,
     +0,0,0,1,1,1,1,1,1,1,1,1,1,1,1/
      DATA LD,XDP/16,
     +0.,0.,1.,0.,1.,1.,0.,1.,
     +0.,0., 1.,0., 1.,1., 0.,1./
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('QUAD')
      MD(4) = ICHAR4('WACH')
      CALL TRCHTA('TEMPERATURE', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
