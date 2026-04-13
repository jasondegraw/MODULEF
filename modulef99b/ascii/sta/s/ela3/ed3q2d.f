      SUBROUTINE ED3Q2D(M)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DESCRIPTION DES CARACTERISTIQUES DE L ELEMENT HEXA3Q2D ELASTIQUE
C ---   INITIALISATION DES TABLEAUX MD ET XDP : CF. BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR A.PERRONNET LAN189 PARIS ET IRIA MARS 1979
C ......................................................................
      DIMENSION M(*),MD(65),XD(85),XDP(84)
      EQUIVALENCE (XD(1),LD) , (XD(2),XDP(1))
      DATA MD/64,0,0,0,200017,7,
     +     20,8,0,3,3,1,1,0,0,
     +     0,0,0,0,0,0,0,0,0,0,0,0,
     +     3, 1,1, 2,1, 3,1, 1,1,1,
     +     20*1,8*1/
      DATA LD/84/,XDP/
     +  0.,0.,0.,1.,0.,0.,1.,1.,0.,0.,1.,0.,
     +  0.,0.,1.,1.,0.,1.,1.,1.,1.,0.,1.,1.,
     +  .5,0.,0., 1.,.5,0., .5,1.,0.,0.,.5,0.,
     +  0.,0.,.5, 1.,0.,.5, 1.,1.,.5, 0.,1.,.5,
     +  .5,0.,1., 1.,.5,1., .5,1.,1., 0.,.5,1.,
     +  0.,0.,0.,1.,0.,0.,1.,1.,0.,0.,1.,0.,
     +  0.,0.,1.,1.,0.,1.,1.,1.,1.,0.,1.,1./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('HEXA')
      MD(4) = ICHAR4('3Q2D')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN YDEPLACEMENT EN Z',
     +   MD(16), 12)
      CALL DOMAIL(M,M,MD,XD)
      END
