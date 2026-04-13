      SUBROUTINE TDMT10(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                 S.P. TDMT10
C                 -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIAMT10 THERMIQUE
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: DUPUY J M LAN189 JANVIER 1980
C ......................................................................
      DIMENSION M(*),MD(29),XDP(12),XD(13)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/28,0,0,0,100034,3,3,3,0,2,1,1,1,0,0,
     +0,0,0,0,
     +1,1,1,18,1,1,1,1,1,1/
      DATA LD,XDP/12,
     +0.5,0.,0.5,0.5,0.,0.5,0.,0.,1.,0.,0.,1./
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('MT10')
      CALL TRCHTA('GRADIENT', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
