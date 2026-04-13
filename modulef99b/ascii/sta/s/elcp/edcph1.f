      SUBROUTINE EDCPH1(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT:DESCRIPTION DES CARACTERISTIQUES DE L'ELEMENT DE PLAQUE TRIA CPH1
C ---
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : S. FAYOLLE     INRIA
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*),MD(49),XDP(18),XD(19)
      EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))
      DATA MD/48,0,0,0,200065,3,3,3,0,3,
     +        3,1,1,0,1,
     +        0,0,0,0,0,0,0,0,0,0,0,0,
     +        3,1,3,2,3,3,3,1,2,3,1,2,3
     +        ,1,2,3,1,1,1,1,1,1/
      DATA LD/18/,XDP/0.,0.,0.,1.,0.,0.,0.,1.,0.,
     +                0.,0.,0.,1.,0.,0.,0.,1.,0./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('TRIA')
      MD(4) = ICHAR4('CPH1')
      CALL TRCHTA(
     +   'DEPLACEMENT EN XDEPLACEMENT EN YDEPLACEMENT EN Z',
     +   MD(16), 12)
      CALL DOMAIL(M,M,MD,XD)
      END
