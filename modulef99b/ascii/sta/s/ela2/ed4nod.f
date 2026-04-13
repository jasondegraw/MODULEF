      SUBROUTINE ED4NOD(M)
C     $$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
C     $                                                         $
C     $    SOUS PROGRAMME DE DEFINITION DE L'ELEMENT LINK4NOD   $
C     $                                                         $
C     $$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
C
C     BUT: DESCRIPTION DES CARACTERISTIQUES DE L'ELEMENT LINK4NOD
C     ~~~
C ======================================================================
C     PROGRAMMEUR: N.TAKORABET CEBTP/SES  ST-REMY (PARIS) MAI/1986
C ======================================================================
C
      DIMENSION M(*),MD(38),XD(17),XDP(16)
      EQUIVALENCE (XD(1),LD) , (XD(2),XDP(1))
      DATA MD/41,0,0,0,200044,4,
     +  4,4,0,2,2,1,1,0,1,
     +  0,0,0,0,0,0,0,0,
     +  2,1,1,2,1,1,1,
     +  4*1,4*1/
      DATA LD/16/,XDP/
     +  -1.,0.,1.,0.,1.,0.,-1.,0.,
     +  -1.,0.,1.,0.,1.,0.,-1.,0./
C
      MD(2)=ICHAR4('ELAS')
      MD(3)=ICHAR4('LINK')
      MD(4)=ICHAR4('4NOD')
      CALL TRCHTA('DEPLACEMENT EN XDEPLACEMENT EN Y',MD(16),8)
      CALL DOMAIL(M,M,MD,XD)
      END
