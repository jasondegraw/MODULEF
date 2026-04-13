      SUBROUTINE ED2P3D(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. ED2P3D
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIA2P3D ELASTIQUE
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : L. FERRAGUT   LAN      PARIS   SEPTEMBRE  1980
C ......................................................................
C
      DIMENSION M(*),MD(40),XD(13),XDP(12)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/39,0,0,0,200004,3,
     +           3,3,0,2,2,1,1,0,1,
     +           0,0,0,0,
     +           0,0,0,0,
     +           2,1,3,2,3,1,2,3,1,2,3,3*1,3*1/
      DATA LD/12/,XDP/
     + 0.,0.,1.,0.,0.,1.,
     + 0.,0.,1.,0.,0.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('2P3D')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN Y', MD(16), 8)
      CALL DOMAIL(M,M,MD,XD)
      END
