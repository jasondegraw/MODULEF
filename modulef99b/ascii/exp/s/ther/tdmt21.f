      SUBROUTINE TDMT21(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C            S.P. TDMT21
C            -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT TRIAMT21 THERMIQUE
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. TD2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: DUPUY J M LAN189 PARIS MARS 1980
C ......................................................................
      DIMENSION M(*),MD(32),XDP(18),XD(19)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/31,0,0,0,100036,
     +3,6,3,0,2,1,1,1,0,0,
     +0,0,0,0,
     +1,1,1,18,1,1,1,1,1,1,1,1,1/
      DATA LD,XDP/18,
     +0.2113249,0.,0.7886751,0.,0.7886751,0.2113249,
     +0.2113249,0.7886751,0.,0.7886751,0.,0.2113249,
     +0.,0.,1.,0.,0.,1./
C
      MD(2) = ICHAR4('THER')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('MT21')
      CALL TRCHTA('GRADIENT', MD(16), 4)
      CALL DOMAIL(M,M,MD,XD)
      END
