      SUBROUTINE TDM3T1(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. TDM3T1
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TETRM3T1 THERMIQUE
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR:DUPUY J M,LAN189,PARIS,JUILLET 1980
C ......................................................................
      DIMENSION M(*),MD(31),XDP(24),XD(25)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/30,0,0,0,100025,
     +5,4,4,0,3,1,1,1,0,0,
     +0,0,0,0,
     +1,1,1,18,1,1,1,1,1,1,1,1/
      DATA LD,XDP/24,
     +0.3333334,0.3333334,0.,0.,0.3333334,0.3333334,
     +0.3333334,0.,0.3333334,0.3333334,0.3333334,
     +0.3333334,0.,0.,0.,1.,0.,0.,0.,1.,0.,0.,0.,1./
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('TETR')
      MD(4) = ICHAR4('M3T1')
      CALL TRCHTA('GRADIENT', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
