       SUBROUTINE TYPFAC(NCGE,NFTRI,NFQUA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DONNER LE NOMBRE DE FACES TRIANGULAIRES ET QUADRANGULAIRE DE
C      L'ELEMENT DE CODE NCGE
C ---   L'ELEMENT :  1 : NOEUD ----------> 10 : CHARNIERE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : MULLER INRIA 88
C ....................................................................
      DIMENSION NARET(2,10)
      DATA NARET/ 0,0 ,0,0, 1,0, 0,1, 4,0, 2,3, 0,6, -100,-100, -100,
     +      -100,-100 ,-100/
      NFTRI = NARET(1,NCGE)
      NFQUA = NARET(2,NCGE)
      END
C
