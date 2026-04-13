      SUBROUTINE TDM3H1(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. TDM3H1
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT HEXAM3H1 THERMIQUE
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR:DUPUY J M,LAN189,PARIS,JUILLET 1980
C ......................................................................
      DIMENSION M(*),MD(37),XDP(42),XD(43)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/36,0,0,0,100041,
     +7,6,8,0,3,1,1,1,0,0,
     +0,0,0,0,
     +1,1,1,18,14*1/
      DATA LD,XDP/42,
     +0.5,0.5,0.,0.,0.5,0.5,0.5,0.,0.5,
     +0.5,0.5,1.,1.,0.5,0.5,0.5,1.,0.5,
     +0.,0.,0.,1.,0.,0.,1.,1.,0.,0.,1.,0.,
     +0.,0.,1.,1.,0.,1.,1.,1.,1.,0.,1.,1./
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('HEXA')
      MD(4) = ICHAR4('M3H1')
      CALL TRCHTA('GRADIENT', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
