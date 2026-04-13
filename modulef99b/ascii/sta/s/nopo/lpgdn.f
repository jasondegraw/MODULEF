      FUNCTION LPGDN(NOP5,NELEM,NCOPNP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA PLUS GRANDE DIFFERENCE ENTRE LES NUMEROS DE
C  ---   DEUX NOEUDS D UN MEME ELEMENT, PLUS 1
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  NOP5   : TABLEAU D'UNE S.D. NOPO
C  NELEM  : NOMBRE D'ELEMENTS DECRITS DANS NOP5
C  NCOPNP : 1 SI NOEUDS ET POINTS COINCIDENT PARTOUT , 0 SINON
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMEUR : LAUG PATRICK - IRIA.LABORIA - 14/12/77
C  ...................................................................
      DIMENSION NOP5(*)
      LPGDNP = 0
      INOP5 = 1
      DO 100 IELEM = 1,NELEM
         I1 = INOP5+4
         I2 = INOP5+NOP5(INOP5+3)+3
         NOMIN = NOP5(I1)
         NOMAX = NOMIN
         DO 200 I = I1+1,I2
            NO = NOP5(I)
            IF(NOMIN.GT.NO) NOMIN = NO
            IF(NOMAX.LT.NO) NOMAX = NO
  200    CONTINUE
         LPGDNP = MAX0(LPGDNP,NOMAX-NOMIN)
         INOP5 = ISNOP5(NOP5,INOP5,NCOPNP)
  100 CONTINUE
      LPGDN=LPGDNP+1
      END
