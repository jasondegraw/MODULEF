      SUBROUTINE TDAP3D (M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. TDAP3D
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIAAP3D THERMIQUE
C ----
C ----------------------------------------------------------------------
C PROGRAMMEUR : E. LACOSTE   L.GENIE MECANIQUE  UNIV. BORDEAUX I OCT.90
C ----------------------------------------------------------------------
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
      DIMENSION M(*),MD(31),XD(13),XDP(12)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/30,0,0,0,100050,3,
     & 3,3,0,2,1,1,1,0,1,
     & 0,0,0,0,
     & 1,1,3,1,2,3,1,1,1,1,1,1/
      DATA LD/12/,XDP/
     & 0.,0.,1.,0.,0.,1.,
     & 0.,0.,1.,0.,0.,1./
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('AP3D')
      CALL TRCHTA('TEMPERATURE', MD(16), 4)
      CALL DOMAIL (M,M,MD,XD)
      END
