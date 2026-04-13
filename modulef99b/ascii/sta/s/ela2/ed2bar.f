      SUBROUTINE ED2BAR(M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DESCRIPTION DES CARACTERISTIQUES DE L'ELEMENT BARRE A ROTULES
C  ---   U,V ( CF SP ED2P1D OU BROCHURE 95 )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B .ROUSSELET UNIVERSITE DE NICE ET  INRIA 1986
C  ...................................................................
      DIMENSION M(*),MD(34),XD(9),XDP(8)
      EQUIVALENCE (XD(2),XDP(1)),(XD(1),LD)
      DATA MD/33,0,0,0,200028,
     +          2,2,2,0,2,2,1,1,0,1,
     +          8*0,
     +          2,1,1,2,1,1,1,1,1,1,1/
      DATA LD,XDP/8, 0.,0.,1.,0.,0.,0.,1.,0./
C
      MD(2) = ICHAR4('ELAS')
      MD(3) = ICHAR4('SEGM')
      MD(4) = ICHAR4('2BAR')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN Y',
     +            MD(16),8)
      CALL DOMAIL(M,M,MD,XD)
      RETURN
C
      END
