      SUBROUTINE CHEINV(NBFR,NOFR,NTYN4,NTYN5,NTYNOE,NTATYP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  CHEINV : CHERCHE LES TYPES DE NOEUDS CONTENANT UNE INCONNUE
C  ------   VARIATIONNELLE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES :
C  ----------
C  NBFR         : NOMBRE DE NUMEROS DE REFERENCE
C  NOFR(NBFR,3) : NOFR(NBFR,1) = NUMERO DE REFERENCE DE LA FRONTIERE
C                 NOFR(NBFR,2) = NUMERO DE L'INCONNUE VARIATIONNELLE
C                 NOFR(NBFR,3) = NMEMONIQUE DU D.L  A BLOQUER
C  NTYN4        : LE TABLEAU TYNO4 DE LA S.D. TYNO .
C  NTATYP       : TABLEAU DE DIMENSION  (NBFR,2*NTYNOE+1)
C                 NTATYP(I,1)   : NOMBRE DE TYPES DE NOEUDS QUI
C                                 CONTIENNENT L'INCONNUE I
C                 NTATYP(I,2*J) : NUMERO DU MNEMONIQUE ASSOCIE A LA
C                                 I-EME INCONNUE DS LE TYPE DE
C                                 NOEUD NTATYP(I,2*J+1)
C                 NTATYP(I,2*J+1): LE TYPE DE NOEUD
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA VIDRASCU   INRIA   JANVIER 1979
C  ...................................................................
      DIMENSION  NOFR(NBFR,3),NTYN4(*),NTATYP(NBFR,*),NTYN5(*)
  120 FORMAT(' NINC :',I3)
  110 FORMAT(' TYPE DU NOEUD :',I3,' MNEMONIQUES DANS TYNO ET NOFR :',
     +       2(2X,A4))
  130 FORMAT(' IAD :',I3,' NTYN5(',I3,' ) :',I3)
  100 FORMAT(5('  NTATYP(',I3,',',I3,' ) :',I3))
C
C  INITIALISATIONS
C  ---------------
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      NN = NTYNOE*2 + 1
      DO 1 I=1,NBFR
         DO 1 J=1,NN
            NTATYP(I,J) = 0
    1 CONTINUE
      IAD = 0
      DO 2 I=1,NTYNOE
         K1  = 0
    7    IAD = IAD + 1
         NINC = NTYN4(IAD)
         NDLI = NTYN4(IAD+1)
C
C       L'INCONNUE NINC EST-ELLE A BLOQUER?
C
         DO 3 J=1,NBFR
            NBR = 2*NTATYP(J,1)
            IF ( NINC .NE. NOFR(J,2) ) GO TO 3
            IF ( IMPRE .LT. -4 ) WRITE (IMPRIM,120) NINC
            DO 4 K=1,NDLI
               IF ( NTYN4(IAD+K+1) .EQ. NOFR(J,3) ) GO TO 5
               IF ( IMPRE .LT. -4 ) WRITE (IMPRIM,110) I,NTYN4(IAD+K+1),
     +                         NOFR(J,3)
               GO TO 4
    5          NBR = NBR + 2
               NTATYP(J,NBR)   = K + K1
               NTATYP(J,1)     = NTATYP(J,1) + 1
               NTATYP(J,NBR+1) = I
               GO TO 6
    4       CONTINUE
    6       CONTINUE
    3    CONTINUE
         IAD = IAD + NDLI + 1
         IP1 = I + 1
         IF ( IMPRE .LT. -4 ) WRITE (IMPRIM,130) IAD,IP1,NTYN5(IP1)
         IF ( IAD .EQ. NTYN5(IP1) ) GO TO 2
         K1 = K1 + NDLI
         GO TO 7
    2 CONTINUE
      IF ( IMPRE .LT. 0 ) WRITE (IMPRIM,100) ((I,J,NTATYP(I,J),J=1,NN),
     +                    I=1,NBFR)
C
      END
