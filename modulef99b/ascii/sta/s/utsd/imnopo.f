      SUBROUTINE  IMNOPO(M,NFNOPO,NINOPO,IMPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DES TABLEAUX DE LA SD NOPO , CROISSANTE AVEC IMPR
C  ---    FICHIER NFNOPO ( OU MC SI 0 ) , NIVEAU NINOPO
C  ...................................................................
      DIMENSION M(*),MCNOPO(19)
      CHARACTER*8 TEXTE
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      EQUIVALENCE (NENOPO,MCNOPO(1))
C
C    ADRESSER ET LIRE LA S.D. NOPO
C    -----------------------------
      IF(IMPR.EQ.0)RETURN
      IMPRIM = IINFO('I')
      CALL SDREST(M,'NOPO',NFNOPO,NINOPO,MCNOPO,19,NNOPO,IANOPO)
      IMPR1=IABS(IMPR)
C
C    LE TITRE
C    --------
      NCOPNP = M(IANOP2 + 3)
      NE     = M(IANOP2 + 4)
      NP     = M(IANOP2 + 21)
      NTY    = M(IANOP2 + 22)
      NTACOO = M(IANOP2 + 26)
C
C    IMPRESSION DES TABLEAUX NOP0,NOP1 ET ASSOCIES
C    ---------------------------------------------
      IF(IMPR1.GE.2) CALL IMTA01(M,M(IANOP0),M(IANOP1),IMPR1)
C
C    TABLEAU NOP2
C    ------------
      CALL IMNOP2(M(IANOP2))
C
C    TABLEAU NOP3
C    ------------
      IF (M(IANOP2+24) .EQ. 0) GO TO 28
      IF (IMPR1 .LT. 3) GO TO 28
      NBEGM = M(IANOP2+24)
      WRITE (IMPRIM,1030)
      WRITE (IMPRIM,1037)
      WRITE (IMPRIM,1031)
      DO 2 I=1,NBEGM
         WRITE (IMPRIM,1034) I,M(IANOP3+I-1)
    2 CONTINUE
      WRITE (IMPRIM,1037)
   28 CONTINUE
C
C    TABLEAU NOP4
C    ------------
      IF(IMPR1.LT.5) GO TO 60
      WRITE (IMPRIM,1040)
      IF(IMPR1.LT.9) NP = MIN(10,NP)
      IF(IMPR1.LT.9) NE = MIN(10,NE)
      NDIM = M(IANOP2)
      CALL IMCOO1(M,M(IANOP4),M(IANOP4),NP,NDIM,NTY,NTACOO)
C
C    TABLEAU NOP5
C    ------------
      IA = IANOP5 - 1
      WRITE (IMPRIM,1050)
      DO 50 I=1,NE
         CALL IMNOP5(NCOPNP,I,M,IA)
   50 CONTINUE
   60 CONTINUE
C
C1030 FORMAT(/' TABLE   N O P 3'/1X,16('-')//                           #GB
C    +' ADRESSE IN NOP5 OF THE BEGINNING OF THE COARSE ELEMENTS',/)     #GB
C1031 FORMAT(1X,38('-')/' | COARSE ELEMENT   | ADRESSE (NOP5) |'/       #GB
C    +       1X,38('-'))                                                #GB
C1034 FORMAT(' |',4X,I6,4X,'|',4X,I6,4X,'|')                            #GB
C1037 FORMAT(1X,38('-'))                                                #GB
C1040 FORMAT(/'  TABLE  N O P 4'/1X,16('-')/'  COORDINATES OF POINTS'//)#GB
C1050 FORMAT(/'  TABLE  N O P 5'/1X,16('-')/'  DESCRIPTION OF '         #GB
C    +,'ELEMENTS'/)                                                     #GB
C
 1030 FORMAT(/'TABLEAU  N O P 3'/1X,16('-')//                           #F
     +      ' ADRESSE DANS NOP5 DU DEBUT DES ELEMENTS GROSSIERS',/)     #F
 1031 FORMAT(1X,38('-')/' | ELEMENT GROSSIER | ADRESSE (NOP5) |'/       #F
     +       1X,38('-'))                                                #F
 1034 FORMAT(' |',4X,I6,4X,'|',4X,I6,4X,'|')                            #F
 1037 FORMAT(1X,38('-'))                                                #F
 1040 FORMAT(/'TABLEAU  N O P 4'/1X,16('-')/'  COORDONNEES DES ',       #F
     +         'POINTS'//)                                              #F
 1050 FORMAT(/'TABLEAU  N O P 5'/1X,16('-')/'  DESCRIPTIF DES ',        #F
     +         'ELEMENTS'/)                                             #F
C
      END
