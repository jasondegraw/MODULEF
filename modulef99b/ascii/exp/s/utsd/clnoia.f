      SUBROUTINE CLNOIA(NCOPNP,NOP5,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CLEAR LE TABLEAU NOP5 ( CF. CLNOPO )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  OUT : IA , IAS , IAR , IAF , NOPO ET NPO
C  --   ADRESSES DES REFERENCES OU 0 , TABLEAU DES POINTS , LEUR NOMBRE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HECHT INRIA
C  ...................................................................
      DIMENSION NOPO(*),NOP5(*)
      IAS = 0
      IAR = 0
      IAF = 0
      NCGE = NOP5(IA)
      IA = IA+1
      NMAE = NOP5(IA)
      IA = IA+2
C      NDSDE = NOP5(IA)
C      IA = IA+1
      NNO = NOP5(IA)
      DO 1 I=1,NNO
         IA = IA + 1
         NOPO(I) = NOP5(IA)
    1 CONTINUE
      IF ( NCOPNP .EQ. 1 ) GO TO 3
      IA = IA + 1
      NPO = NOP5(IA)
      DO 2 I = 1,NPO
         IA = IA+1
         NOPO(I) = NOP5(IA)
    2 CONTINUE
      GO TO 5
    3 CONTINUE
      NPO = NNO
    5 CONTINUE
      IA = IA+1
      IF (NMAE.EQ.0) RETURN
      IF (NCGE.GT.9) RETURN
      INING = NOP5(IA)
      KS = NBSOME(NCGE)
      KA = KS+NBARET(NCGE)
      KF = NBSOME(NCGE) + NBARET(NCGE) + NBFACE(NCGE)
      GOTO (30,40,50) INING
   30 K1 = KA+1
      IAF = IA + 1
      IA = IAF + KF - K1
   40 K1 = KS+1
      IAR = IA + 1
      IA = IAR + KA - K1
   50 CONTINUE
      IAS = IA + 1
      IA = IAS + KS
      END
