      SUBROUTINE CLMAI5(MAI2,MAIC,MAIL,COO4,IA,NTYE,NDSDE,NNO,NONO,NPO
     +                  ,NOPOI,COORP,NREF,NCGE,IFLAG)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT   :  LIRE LE TABLEAU MAIL  ET LE METTRE EN CLAIR (!)
C   ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  MAIL,MAIC,MAI2    : TABLEAU DE LA S.D MAIL
C  IA      :  POSITIONNEMENT DANS LE TABLEAU MAIL AU DEBUT DE L'ELEMENT
C              COURANT
C  IFLAG   : = 0 ON LIT TOUT LE TABLEAU MAIL
C            = 1 ON LIT TOUT LE TABLEAU MAIL SAUF LES REFERENCES
C  OUT :
C  ---
C  MEMES MNEMONIQUES QUE DANS LA BROCHURE < DESCRIPTION DES S.D. >
C  IA      : ACTUALISE ( DEBUT DE L ELEMENT SUIVANT DANS TOUS LES CAS )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS :  B. MULLER FEVRIER 1987
C  ....................................................................
C  DATA DES NOMBRES DE SOMMETS,ARETES,FACES PAR TYPE D ELEMENT
      DIMENSION MAIL(*),MAIC(*),COO4(*),NONO(*),NOPOI(*),COORP(*)
     +          ,NREF(*),MAI2(*)
  100 FORMAT(' CAS NON TRAITE OU IMPOSSIBILITE DANS CLMAIL',/,
     +       ' NCARAC =',I9,/,' NCGE =',I9,' STOP.....',/,132('&'))
C
      NDIM   = MAI2(1)
      NCOPNP = MAI2(8)
      NCARAC = MAI2(7)
      IA = IA+1
      NTYE   = MAIL(IA)
      IA = IA+1
      NMAE   = MAIL(IA)
      IA = IA+1
      NDSDE  = MAIL(IA)
      IA = IA+1
      IF (NCARAC .NE. 0) GO TO 20
      IA = IA+1
      NNO    = MAIL(IA)
      DO 1 I=1,NNO
         IA = IA+1
         NONO(I) = MAIL(IA)
    1 CONTINUE
      IF (NCOPNP .EQ. 1) GOTO 3
      IA = IA+1
      NPO    = MAIL(IA)
      DO 2 I=1,NPO
         IA = IA+1
         NOPOI(I) = MAIL(IA)
    2 CONTINUE
      GOTO 5
    3 NPO    = NNO
      DO 4 I=1,NPO
         NOPOI(I) = NONO(I)
    4 CONTINUE
    5 IB = 0
      DO 6 I=1,NPO
         NP = (NOPOI(I)-1)*NDIM
         DO 6 J=1,NDIM
            IB = IB+1
            COORP(IB) = COO4(NP + J)
    6 CONTINUE
      NCGE = MAIC(NTYE)
      IA = IA+1
      IF ( IFLAG .EQ. 1 ) THEN
C
         IA = IA + NMAE
         RETURN
      ENDIF
C     MISE DE L'ADRESSE A JOUR ET RETOUR AU PROGRAMME APPELANT
         NBRE = NBSOME(NCGE) + NBARET(NCGE) + NBFACE(NCGE)
         DO 7 I=1,NBRE
           NREF(I) = 0
    7    CONTINUE
      IF (NMAE .EQ .0) RETURN
      INING = MAIL(IA)
      KS = NBSOME(NCGE)
      KA = KS+NBARET(NCGE)
      KF = NBSOME(NCGE) + NBARET(NCGE) + NBFACE(NCGE)
      GOTO (8,10,12),INING
    8 K1 = KA+1
      IF(K1 .GT. KF) GOTO 20
      DO 9 I=K1,KF
         IA = IA+1
         NREF(I) = MAIL(IA)
    9 CONTINUE
   10 K1 = KS+1
      IF(K1 .GT. KA) GOTO 20
      DO 11 I=K1,KA
         IA = IA+1
         NREF(I) = MAIL(IA)
   11 CONTINUE
   12 K1 = 1
      IF(K1 .GT. KS) GOTO 20
      DO 13 I=1,KS
         IA = IA+1
         NREF(I) = MAIL(IA)
   13 CONTINUE
      IA = IA+1
      RETURN
   20 IMPRIM = IINFO('I')
      WRITE (IMPRIM,100) NCARAC,NCGE
      STOP
      END
