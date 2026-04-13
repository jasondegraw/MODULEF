      SUBROUTINE EDCQFA(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT:DESCRIPTION DES CARACTERISTIQUES DE L'ELEMENT DE COQUE TRIA CQFA
C ---
C INITIALISATION DES TABLEAUX MD ET XDP : CF. S.P. ED2P1D OU BROCHURE 95
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEURS : P. SAMIER
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*),MD(64),XDP(18),XD(19)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/63,0,0,0,200052,3,3,3,0,3,
     +        6,1,1,0,1,
     +        0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     +        6,1,1,2,1,3,1,4,1,5,1,6,1,1,1,1,1,1,1
     +        ,1,1,1,1,1,1/
      DATA LD/18/,XDP/0.,0.,0.,1.,0.,0.,0.,1.,0.,
     +                0.,0.,0.,1.,0.,0.,0.,1.,0./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('CQFA')
      CALL TRCHTA(
     +   'DEPLACEMENT EN XDEPLACEMENT EN YDEPLACEMENT EN Z'
     +// 'ROTATION EN X   ROTATION EN Y   ROTATION EN Z   ',
     +   MD(16), 24)
      CALL DOMAIL(M,M,MD,XD)
      END
