      SUBROUTINE CHACOU(M,XM,MAI2,MAI3,MAIB,MAIC,MAIL,SOLU,COO4,IANCB,
     +           COUMIN,COUMAX,NTYCOU,NDLCOU,NBCOUP,NBTRI)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CHARGER LA SOLUTION POUR LA VISUALISATION D'UNE COUPE EN
C   ---    BIDIMENSIONNEL .
C   PARAMETRES D ENTREE :
C   ---------------------
C   M,XM    : SUPER-TABLEAU DE TRAVAIL
C   MAI (2 3 C L) : TABLEAU DE LS S.D MAIL
C   SOLU    : TABLEAU CONTENANT LA SOLUTION . ELLE EST RANGEE PAR DEGRES
C             DE LIBERTE SOLU(1..NOE,NBDL) ATTENTION NBDL N'EST PAS
C             ORDONNE IL CORRESPOND A L'ORDRE D'APPARITION DANS NDLCOU
C  NBDL     : NOMBRE DE D.L DIFFERENT .NBDL N'EST PAS UN PARAMETRE IL
C             SERA RECALCULE
C  NBCOUP   : NOMBRE DE COUPE A TRAITER
C  NTYCOU   : TYPE DE LA COUPE (OU SOLUTION A CALCULER)
C  NDLCOU   : NUMERO DU D.L ASSOCIE A CHAQUE COUPE
C  COO4     : TABLEAU 4 DE LA S.D COOR
C
C  PARAMETRE DE SORTIE :
C  ---------------------
C   COUMIN  : MINIMUN  DE CHACUNE DES COUPES
C   COUMAX  : MAXIMIUN DE CHACUNE DES COUPES
C   IACNB   : ADRESSE DANS M DE L'ENSEMBLE DES SOLUTIONS ELLES SONT
C             STOCKEE LES A LA SUITE DES AUTRES
C   NBTRI   : NOMBRE D'ELEMENTS P1 ISSUE DU MAILLAGE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : B. MULLER  INRIA 1987
C  .....................................................................
      EXTERNAL ALPHA
      DIMENSION M(*),XM(*),MAI2(*),MAI3(*),MAIL(*),MAIC(*),COO4(*),
     +         SOLU(*),MAIB(*)
      DIMENSION NONO(20),NOPOI(20),COORP(60),XX(48),YY(48),SOL(100),
     +   COUMIN(NBCOUP),COUMAX(NBCOUP),NTYCOU(NBCOUP),LST(10),SOLS(3)
     +   ,NDLCOU(NBCOUP),LST1(10)
      CHARACTER*4 CHAR4,NOM1,NOM2
 1001 FORMAT(' %% ERREUR CHACOU : NDIM =',I4,' AU LIEU DE 2')
 1002 FORMAT(' %% ERREUR CHACOU : OPTION NOPFI EGALE 1 NON PROGRAMMEE')
 1003 FORMAT(' %% ERREUR CHACOU : M INSUFFISANT',I9)
      IMPRIM = IINFO('I')
C
C   BOUCLE SUR LES ELEMENTS
C   -----------------------
      NBDL    = 1
      NOPOI(1)  = NDLCOU(1)
      DO 42 I =  1 , NBCOUP
        K1 = NBDL
        DO 43 K = 1 , K1
          IF (NDLCOU(I) .EQ. NOPOI(K)) THEN
            LST1(I) = K
            GOTO 42
          ENDIF
          NBDL = NBDL + 1
          NOPOI(NBDL) = NDLCOU(I)
          LST1(I)   = NBDL
   43   CONTINUE
   42 CONTINUE
      ISUP = 1
      NE    = MAI3(1)
      NOE   = MAI3(2)
      NOPFI = MAI2(12)
C      NDIM  = MAI2(1)     OPTIM
      DO 8 I = 1 , NBCOUP
        COUMIN(I)  = RINFO('GRAND')
        COUMAX(I)  = -RINFO('PETIT')
    8 CONTINUE
      CALL MAXTAM(M,IANCB,LCOUP)
      CALL READRE(2,'COUP',IANCB,LCOUP,M,NRET)
C
      LCOUP   =  LCOUP / (6 + 3*NBCOUP)
      IAC     = IANCB
      IAC1    = IAC
      DO 15 I = 1 , NBCOUP
   15   LST(I) = 6 * LCOUP + 3*(I-1)*LCOUP
      NBTRI   = 0
      IA      = 1
C     BOUCLE SUR LES ELEMENTS
      DO 14 N = 1,NE
        IF ( NOPFI .EQ. 1 ) THEN
          IMPRIM = IINFO('I')
          WRITE(IMPRIM,1002) NOPFI
          STOP
C         READ (NFMAIL) LE,(MAIL(J),J=1,LE)
         ENDIF
         CALL CLMAI5(MAI2,MAIC,MAIL,COO4,IA,NTYE,NDSDE,NNO,NONO,NPO,
     +        NOPOI,COORP,NONO,NCGE,1)
C  ---      DIMENSION DE L ESPACE  ---
         NDIM = MAI2(1)
         IF ( NDIM .NE. 2) THEN
           WRITE (IMPRIM,1001)
           STOP
         ENDIF
         IAC11 = IAC
         IAC12 =IAC1
         DO 9 K1 = 1 , NBCOUP
           IAC= IAC11
           IAC1 =IAC12
C
C           CHOIX DE LA SOLUTION
C
            NBDL = LST1(K1)
            K = (NBDL -1)* NOE+ 1
C
C  ---     NOMBRE D ELEMENT P1 DANS L ELEMENT  ---
C
           NOM1 = CHAR4(MAIB(4*NTYE-2))
           NOM2 = CHAR4(MAIB(4*NTYE-1))
           CALL RANGPQ(NOM1,NOM2,NCGE,NNO,NONO,NPO,NOPOI,COORP,
     +                 SOLU(K),XX,YY,SOL,NP1)
           DO 13 NB=1,NP1
             NBTRI = NBTRI + 1
             IF ( NBTRI .GT. LCOUP ) THEN
                WRITE(IMPRIM,1003) LCOUP
                STOP
             ENDIF
C           ---   LES COORDONNEES DES SOMMETS
             DO 11 J=1,3
               JJ = 3 * ( NB - 1 ) + J
               XM(IAC + 2*(J-1)     ) = XX(JJ)
               XM(IAC + 2*(J-1) + 1 ) = YY(JJ)
   11        CONTINUE
C
C          ---   CALCUL DE LA FONCTION DE LA SOLUTION : SOL -> SOLS
C
             K = 3 * ( NB - 1 ) + 1
             ICHOIX = NTYCOU(K1)
             CALL FONCAL(XM(IAC),SOL(K),SOLS,ICHOIX,ALPHA,ISUP,
     +              COUMIN(K1),COUMAX(K1))
C          ---   LES VALEURS DE LA FONCTION EN CES POINTS
              DO 12 J=1,3
                XM(IAC1 + LST(K1) + J - 1 ) =  SOLS( J )
   12         CONTINUE
            IAC = IAC + 6
            IAC1 = IAC1 + 3
   13     CONTINUE
    9   CONTINUE
   14 CONTINUE
C
C    REAJUSTAGE DES TABLEAUX
      LONG  = 6 * NBTRI
      DO 16 K = 1 , NBCOUP
        LONG2 = 3 * NBTRI
        IACNB1= IANCB + LONG - 1
        IAC1  = IANCB + LST(K) -1
      DO 20 I = 1 , LONG2
   20   XM(IACNB1 + I) = XM(IAC1 + I)
      LONG = LONG + LONG2
   16 CONTINUE
      CALL READRE(2,'COUP',IANCB,LONG,M,NRET)
      END
