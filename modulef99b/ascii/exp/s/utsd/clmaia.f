      SUBROUTINE CLMAIA(NCOPNP,MAIL,MAIC,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  LIRE LE TABLEAU MAIL  ET LE METTRE EN CLAIR (!)
C  ---
C  OUT :
C  ---
C  MEMES MNEMONIQUES QUE DANS LA BROCHURE < DESCRIPTION DES S.D. >
C  IA , IAS , IAR , IAF , NOPO ET NPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS :  P.L. GEORGE  (F. HECHT)   .  INRIA   . JUIN 1982
C  ....................................................................
      DIMENSION NOPO(*)
      INTEGER MAIL(*),MAIC(*)
C
      IAS = 0
      IAR = 0
      IAF = 0
      IA = IA+1
      NTYE   = MAIL(IA)
      IA = IA+1
      NMAE   = MAIL(IA)
      IA = IA+3
      NNO    = MAIL(IA)
      DO 1 I=1,NNO
         IA = IA+1
         NOPO(I) = MAIL(IA)
    1 CONTINUE
      IF (NCOPNP .EQ. 1) GOTO 3
      IA = IA+1
      NPO    = MAIL(IA)
      DO 2 I=1,NPO
         IA = IA+1
         NOPO(I) = MAIL(IA)
    2 CONTINUE
      GOTO 5
    3 CONTINUE
      NPO    = NNO
    5 NCGE = MAIC(NTYE)
      IA = IA+1
      IF (NMAE .EQ .0) RETURN
      INING = MAIL(IA)
      KS = NBSOME(NCGE)
      KA = KS + NBARET(NCGE)
      KF = KA + NBFACE(NCGE)
      GOTO (8,10,12),INING
    8 K1  = KA + 1
      IAF = IA + 1
      IA  = IAF + KF - K1
   10 K1  = KS + 1
      IAR = IA + 1
      IA  = IAR + KA - K1
   12 CONTINUE
      IAS = IA + 1
      IA  = IAS + KS
      END
