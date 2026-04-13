      SUBROUTINE REGBAR(COORE,NUME,LNUME,NPT,NP,NPEL,NELEM,NDIM,ITER,
     +                  COORS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : REGULARISER UN MAILLAGE EN DEPLACANT CHAQUE POINT NON FRONTALIER
C ---   AU BARYCENTRE DES BARYCENTRES DES ELEMENTS AUXQUELS IL APPAR-
C       TIENT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE :
C -------------------
C COORE : COORDONNEES INITIALES DES POINTS DU MAILLAGE
C NUME  : TABLEAU DES NUMEROS DES ELEMENTS RANGE DANS L'ORDRE SUIVANT :
C         NOMBRE D'ELEMENTS PUIS NUMEROS DES ELEMENTS
C LNUME : LONGUEUR DU TABLEAU NUME
C NPT   : TABLEAU DES POINTS :
C         SI I EST LE NUMERO D'UN POINT DU MAILLAGE, ON A
C         NPT(I) = ADRESSE DANS NUME DU NOMBRE D'ELEMENTS AUXQUELS
C                  APPARTIENT CE POINT SI CE N'EST PAS UN POINT DE LA
C                  FRONTIERE
C         NPT(I) = 0 SINON
C NP    : NOMBRE DE POINTS DU MAILLAGE
C NPEL  : TABLEAU DES ELEMENTS :
C         SI NO EST LE NUMERO D'UN ELEMENT, ON A
C         NPEL(1,NO) = NUMERO DU TYPE D'ELEMENT
C                      ( 3 : TRIANGLE   4 : QUADRANGLE )
C         NPEL(J+1,NO) = NUMERO DU J-IEME POINT DE NO POUR J=1,--,4
C             ( NPEL(5,NO) = 0 SI L'ELEMENT EST UN TRIANGLE )
C NELEM : NOMBRE D'ELEMENTS DU MAILLAGE
C NDIM  : DIMENSION DE L'ESPACE
C ITER  : NOMBRE D'ITERATIONS
C PARAMETRES DE SORTIE :
C --------------------
C COORS : COORDONNEES FINALES DES POINTS DU MAILLAGE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR  :  NGUYEN SYLVIA        SIMULOG        (07/84)
C ...................................................................
      DIMENSION COORE(NDIM,NP),NUME(LNUME),NPT(NP),NPEL(5,NELEM),
     +          COORS(NDIM,NP),X(3),X1(3),XSAUV(3)
      DIMENSION LISTE(10),CRITER(11)
      INTEGER   SIMT(3),SIMQ(4) 
      REAL      INFINI
      LOGICAL   GAIN
C
 1000 FORMAT(' QUALITES EXTREMES AVANT REGULARISATION : ',
     +       F15.7,1X,F15.7)
 1001 FORMAT(' QUALITES EXTREMES APRES REGULARISATION : ',
     +       F15.7,1X,F15.7)
 1002 FORMAT(' REPARTITION PAR TRANCHE : ',5I8/
     +       '                           ',5I8//)
C
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD') 
      INFINI = 1.E+10
C
      CALL TRTATA(COORE,COORS,NDIM*NP)
C
      IF ( IMPRE .LT. 4 ) GO TO 5
      QUALMI = 1.E+10
      QUALMA = 0.
      DO 1 I=1,10
         LISTE(I)  = 0
         CRITER(I) = FLOAT(I) - 1. 
    1 CONTINUE
      CRITER(11) = QUALMI
      DO 4 I=1,NELEM
         IF ( NPEL(1,I) .EQ. 3 ) THEN
            SIMT(1) = NPEL(2,I)
            SIMT(2) = NPEL(3,I)
            SIMT(3) = NPEL(4,I)
            CALL MESELE(COORE,SIMT,1,QUAL,SURFAC,IRET) 
            QUAL = 1. / QUAL
         ELSE
            SIMQ(1) = NPEL(2,I)
            SIMQ(2) = NPEL(3,I)
            SIMQ(3) = NPEL(4,I)
            SIMQ(4) = NPEL(5,I)
            CALL MESELQ(COORE,SIMQ,1,QUAL,SURFAC,IRET) 
            QUAL = 1. / QUAL
         END IF
         DO 2 J=1,10
            IF ( QUAL.GT.CRITER(J) .AND. QUAL.LE.CRITER(J+1) ) THEN
               LISTE(J) = LISTE(J) + 1
               GO TO 3
            END IF
    2    CONTINUE
    3    CONTINUE
         QUALMI = MIN(QUALMI,QUAL)
         QUALMA = MAX(QUALMA,QUAL)
    4 CONTINUE
C
      WRITE (IMPRIM,1000) QUALMI,QUALMA
      WRITE (IMPRIM,1002) LISTE
C
    5 CONTINUE 
C
      DO 600 K=1,ITER
         DO 500 NO=1,NP
            IA = NPT(NO)
            IF ( IA .EQ. 0 ) GO TO 500
            NBE = NUME(IA)
            DO 10 J=1,NDIM
               X(J) = 0.
   10       CONTINUE 
C           ----    NOUVELLE POSITION  ET QUALITES INITIALES : 
            QUALTI = INFINI
            QUALQI = INFINI 
            DO 20 N1=IA+1,IA+NBE
               NOE1 = NUME(N1)
               NCG1 = NPEL(1,NOE1)
               DO 11 J=1,NDIM
                  X1(J) = 0.
   11          CONTINUE
               IF ( NCG1 .EQ. 3 ) THEN
                  DO 13 I=2,4
                     NOI       = NPEL(I,NOE1)
                     SIMT(I-1) = NOI
                     DO 12 J=1,NDIM
                        X1(J) = X1(J)+COORS(J,NOI)
   12                CONTINUE
   13             CONTINUE
                  CALL MESELE(COORS,SIMT,1,QUAL,SURFAC,IRET)
                  QUALTI = MIN(QUALTI,QUAL)
                  DO 14 J=1,NDIM
                     X1(J) = X1(J)/3.
   14             CONTINUE
               ELSE
                  DO 17 I=2,5
                     NOI       = NPEL(I,NOE1)
                     SIMQ(I-1) = NOI
                     IF ( NOI .NE. NO ) THEN
                        DO 15 J=1,NDIM
                           X1(J) = X1(J)+COORS(J,NOI)
   15                   CONTINUE
                     ELSE
                        DO 16 J=1,NDIM
                           X1(J) = X1(J)+2*COORS(J,NO)
   16                   CONTINUE
                     END IF
   17             CONTINUE
                  CALL MESELQ(COORS,SIMQ,1,QUAL,SURFAC,IRET)
                  QUALQI = MIN(QUALQI,QUAL)
                  DO 18 J=1,NDIM
                     X1(J) = X1(J)/5.
   18             CONTINUE
               END IF
               DO 19 J=1,NDIM
                  X(J) = X(J)+X1(J)
   19          CONTINUE
   20       CONTINUE  
C           
            GAIN = .FALSE.
C           ---   TEST DE L'EFFET :  
            QUALTO = INFINI
            QUALQO = INFINI
            DO 30 J=1,NDIM 
               XSAUV(J)      = COORS(J,NO)
               COORS(J,NO)   = X(J) / NBE
   30       CONTINUE 
            NTRI = 0
            NQUA = 0
            DO 63 N1=IA+1,IA+NBE
               NOE1 = NUME(N1)
               NCG1 = NPEL(1,NOE1)
               IF ( NCG1 .EQ. 3 ) THEN 
                  NTRI = NTRI + 1 
                  DO 61 I=2,4
                     SIMT(I-1) = NPEL(I,NOE1)
   61             CONTINUE
                  CALL MESELE(COORS,SIMT,1,QUAL,SURFAC,IRET)
                  QUALTO = MIN(QUALTO,QUAL)
               ELSE  
                  NQUA = NQUA + 1 
                  DO 62 I=2,5
                     SIMQ(I-1) = NPEL(I,NOE1)
   62             CONTINUE
                  CALL MESELQ(COORS,SIMQ,1,QUAL,SURFAC,IRET)
                  QUALQO = MIN(QUALQO,QUAL)
               END IF
   63       CONTINUE
C           ---   RESULTAT DES COURSES : 
            IF ( NTRI .NE. 0 ) THEN 
               IF ( QUALTO .GE. QUALTI ) GAIN = .TRUE.
            END IF
            IF ( NQUA .NE. 0 ) THEN 
               IF ( QUALQO .GE. QUALQI ) GAIN = .TRUE.
            END IF 
C
            IF ( .NOT. GAIN ) THEN
               DO 450 J=1,NDIM
                  COORS(J,NO) = XSAUV(J)
  450          CONTINUE 
            END IF
  500    CONTINUE
  600 CONTINUE
C
      IF ( IMPRE .LT. 4 ) RETURN
      QUALMI = 1.E+10
      QUALMA = 0.
      DO 101 I=1,10
         LISTE(I)  = 0
         CRITER(I) = FLOAT(I) - 1
  101 CONTINUE
      CRITER(11) = QUALMI
      DO 104 I=1,NELEM
         IF ( NPEL(1,I) .EQ. 3 ) THEN
            SIMT(1) = NPEL(2,I)
            SIMT(2) = NPEL(3,I)
            SIMT(3) = NPEL(4,I)
            CALL MESELE(COORS,SIMT,1,QUAL,SURFAC,IRET)
            QUAL = 1. / QUAL
         ELSE
            SIMQ(1) = NPEL(2,I)
            SIMQ(2) = NPEL(3,I)
            SIMQ(3) = NPEL(4,I)
            SIMQ(4) = NPEL(5,I)
            CALL MESELQ(COORS,SIMQ,1,QUAL,SURFAC,IRET) 
            QUAL = 1. / QUAL
         END IF
         DO 102 J=1,10
            IF ( QUAL.GT.CRITER(J) .AND. QUAL.LE.CRITER(J+1) ) THEN
               LISTE(J) = LISTE(J) + 1
               GO TO 103
            END IF
  102    CONTINUE
  103    CONTINUE
         QUALMI = MIN(QUALMI,QUAL)
         QUALMA = MAX(QUALMA,QUAL)
  104 CONTINUE
C
      WRITE (IMPRIM,1001) QUALMI,QUALMA
      WRITE (IMPRIM,1002) LISTE
      END
