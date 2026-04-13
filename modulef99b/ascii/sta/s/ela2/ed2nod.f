      SUBROUTINE ED2NOD(M)
C     $$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
C     $                                                         $
C     $    SOUS PROGRAMME DE DEFINITION DE L'ELEMENT LINK2NOD   $
C     $                                                         $
C     $$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
C
C     BUT: DESCRIPTION DES CARACTERISTIQUES DE L'ELEMENT LINK2NOD
C     ~~~
C ======================================================================
C     PROGRAMMEUR: N.TAKORABET  CEBTP/SES ST-REMY (PARIS) DEC/1986
C ======================================================================
C
      DIMENSION M(*),MD(34),XD(9),XDP(8)
      EQUIVALENCE (XD(1),LD) , (XD(2),XDP(1))
      DATA MD/33,0,0,0,200043,2,
     +  2,2,0,2,2,1,1,0,1,
     +  0,0,0,0,0,0,0,0,
     +  2,1,1,2,1,1,1,
     +  2*1,2*1/
      DATA LD/8/,XDP/
     +  0.,0.,1.,0.,
     +  0.,0.,1.,0./
C
      MD(2)=ICHAR4('ELAS')
      MD(3)=ICHAR4('LINK')
      MD(4)=ICHAR4('2NOD')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN Y',MD(16),8)
      CALL DOMAIL(M,M,MD,XD)
      END
