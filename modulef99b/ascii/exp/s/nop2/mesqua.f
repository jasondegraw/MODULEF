      SUBROUTINE MESQUA(POINT,NSIMP,N1,N2,QUALMI,QUALMA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : MESURER LA QUALITE DES  TRIANGLES
C  ---   EVALUER QUALTE ( CRITERE DE DECLENCHEMENT )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C POINT    : COORDONNEES DES POINTS (E-S)
C NSIMP    : NUMEROS DES SOMMETS DES SIMPLEXES (E)
C NI1 A N2 : LES ELEMENTS A TESTER PARMI LES NE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE 1989
C  ...................................................................
      DIMENSION POINT(2,*)
      INTEGER NSIMP(3,*)
      DIMENSION LISTE(10),CRITER(11)
  100 FORMAT(' ** MESQUA :  QUALITES MINI ET MAXI : ',2F15.7)           #F
  101 FORMAT(' ** REPARTITION PAR TRANCHE : ',5I8/                      #F
     +       '                              ',5I8)                      #F
C 100 FORMAT(' ** MESQUA :  EXTREME QUALITIES : ',2F15.7)               #GB
C 101 FORMAT(' ** DISTRIBUTION : ',5I8/                                 #GB
C    +       '                   ',5I8)                                 #GB
C
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
C      NET = N2 - N1 + 1
      QUALMI = 1.E+10
      QUALMA = 0.
      DO 1 I=1,10
         LISTE(I)  = 0
         CRITER(I) = FLOAT(I)  - 1.
    1 CONTINUE
      CRITER(11) = QUALMI
      DO 4 I=N1,N2
         CALL MESELE(POINT,NSIMP,I,QUAL,SURFA,IRET) 
         IF ( IRET .EQ. 4 ) GO TO 4 
         QUAL = 1. / QUAL
         DO 2 J=1,10
            IF ( QUAL .GT. CRITER(J) .AND. QUAL .LE. CRITER(J+1) ) THEN
               LISTE(J) = LISTE(J) + 1
               GO TO 3
            END IF
    2    CONTINUE
    3    CONTINUE
         QUALMI = MIN(QUALMI,QUAL)
         QUALMA = MAX(QUALMA,QUAL)
    4 CONTINUE
      IF ( IMPRE .GE. 2 ) THEN
         WRITE (IMPRIM,100) QUALMI,QUALMA
         WRITE (IMPRIM,101) LISTE
      END IF
      END
