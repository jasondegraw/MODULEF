      SUBROUTINE IMB(M,NFB,NIVB,IMPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DES TABLEAUX DE LA SD B , CROISSANTE AVEC IMPR
C  ---    FICHIER NFB ( OU MC SI 0 ) , NIVEAU NIVB
C  ...................................................................
      DIMENSION M(*),NZB(16)
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      EQUIVALENCE (NEB,NZB(1))
C
      IF (IMPR .EQ. 0) RETURN
      IMPRIM = IINFO('I')
      CALL SDREST(M,'B   ',NFB,NIVB,NZB,16,NCB,ICB)
      IF(NFB .GT. 0) READ(NFB) LE,(M(IAB4+I-1),I=1,LE)
      IMPR1 = ABS(IMPR)
C     ---   IMPRESSION DES 2 PREMIERS TABLEAUX   ---
      IF(IMPR1 .GE. 2) CALL IMTA01(M,M(IAB0),M(IAB1),IMPR1)
C     ---   TABLEAU B2 ET B3   ---
      CALL IMB23(M(IAB2),M(IAB3),IMPR1)
      NBLOC  = M(IAB2+5)+1
      NBRTB4 = M(IAB2+7)
C     ---   TABLEAU B4   ---
      IF(IMPR1 .LT. 5) RETURN
      NOE1  = M(IAB2+6) + 1
      ND    = M(IAB2+8)
      I     = 0
      NDSM  = M(IAB2+2)
      NBLOC = NBLOC-1
      M2    = M(IAB2+3)
      IF ( ND .GT. 0 ) THEN
         NTDL = LRNDL1(NOE1,M,ND,NOE1,I)
      ELSE
         WRITE (IMPRIM,700)
         RETURN
      END IF
      IN0 = 0
      DO 5 NBRE=1,NBRTB4
         WRITE (IMPRIM,500) NBRE
         IF ( NBRE .GT. 1  .AND.  NFB .GT. 0 ) READ (NFB) LE,
     +                                         (M(IAB4+K-1),K=1,LE)
         WRITE (IMPRIM,300)
         NBLOCT = NBLOC
         IF(IMPR1 .LT. 10) NBLOCT = MIN(NBLOC,3)
         J1    = 1
         NO    = 1
         NL    = 0
         DO 4 IN=1,NBLOCT
            IN1 = IN + IN0
            IF(NFB .LT. 0) CALL LEPDIR(-NFB,NEB+IN1,M(IAB4),LB4)
            WRITE (IMPRIM,400) IN
            LTB  = M2*(IN-1)
            J2   = M(IAB3+IN)
             N10  = J2-M(IAB3+IN-1)
            IF(IMPR1 .LT. 9) N10 = MIN(N10,10)
            J2   = J1+N10-1
            WRITE (IMPRIM,600)
            ICART = 0
            DO 3 J=J1,J2
               IF(NDL(NO+1) .GE. J) GOTO 1
               NO = NO+1
               NL = 0
    1          NL = NL+1
               IF ( NL .EQ. 1 ) ICART = ICART + 1
               IF ( ICART .LE. 50 ) GO TO 2
               ICART = 1
               WRITE (IMPRIM,600)
    2          CONTINUE
               CALL IMB1(NO,NL,J,NDSM,M(IAB2),LTB,M(IAB4),M(IAB4),
     +                   M(IAB4),M(IAB4),M(IAB4))
    3       CONTINUE
            J1 = M(IAB3+IN)+1
    4    CONTINUE
         IN0 = IN0 + NBLOC
    5 CONTINUE
C
C 300 FORMAT(/'  TABLE B4(NDSM,NTDL) PAGINATED IN 1 OR MORE PAGES'/     #GB
C    +       2X,48('-'))                                                #GB
C 400 FORMAT('  PAGE',I6/2X,10('-'))                                    #GB
C 500 FORMAT(/' TABLE B4(NDSM,NTDL) NUMBER : ',I6/1X,35('-'))           #GB
C 600 FORMAT(1X,54('-'),/,' | NODE ','  | DOF ','| GLOBAL DOF| ',' LOAD #GB
C    +CASE(S)           |',/,1X,54('-'))                                #GB
C 700 FORMAT(/' %%  ERROR IMB : ND = 0 , PLEASE USE MODULE IMBND0 ')    #GB
C
  300 FORMAT(/'  TABLEAU B4(NDSM,NTDL) PAGINE EN 1 OU PLUSIEURS PAGES'/ #F
     +       2X,52('-'))                                                #F
  400 FORMAT('  PAGE',I6/2X,10('-'))                                    #F
  500 FORMAT(/' TABLEAU B4(NDSM,NTDL) NUMERO : ',I6/1X,37('-'))         #F
  600 FORMAT(1X,54('-'),/,' | NOEUD','  | DL  ','| DL GLOBAL | ',' LE (L#F
     +ES) CAS DE CHARGE |',/,1X,54('-'))                                #F
  700 FORMAT(/' %%  ERREUR IMB : ND = 0 , UTILISER LE MODULE IMBND0 ')  #F
C
      END
