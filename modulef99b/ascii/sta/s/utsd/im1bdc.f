      SUBROUTINE IM1BDC (M,XM,DM,NFBDCL,IMPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :      IMPRIME LE CONTENU DE LA S.D BDCL ( TABLEAUX 3 ET ... )
C  ---
C  REMARQUE : ON SUPPOSE DANS CE SP. IMPR > 0
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS SEPTEMBRE 1977
C  .....................................................................
      DOUBLE PRECISION DM
      DIMENSION M(*),XM(*),DM(*)
      CHARACTER*13 NAME(4)
      COMMON/ALBDCL/NEBDCL,NBDC0,IABDC0,LBDC0,NBDC1,IABDC1,LBDC1,
     +                     NBDC2,IABDC2,LBDC2,NBDC3,IABDC3,LBDC3,
     +                     NBDC4,IABDC4,LBDC4,NBDC5,IABDC5,LBDC5,
     +                     NBDC6,IABDC6,LBDC6
  100 FORMAT(/A13,A7,2X,A7/1X,29('-'))
  200 FORMAT('   BLOCAGE TYPE :',I3,' : NOEUD :',I6,' , D.L. :',I3)
  201 FORMAT('   CLAMPING TYPE :',I3,' : NODE :',I6,' , D.O.F. :',I3)
  210 FORMAT('   BLOCAGE TYPE :',I3,' : NOEUDS :',I6,' A :',I6,
     +  ' PAR PAS DE :',I3,' DU D.L. :',I3)
  211 FORMAT('   CLAMPING TYPE :',I3,' FROM NODE :',I6,' TO :',I6,
     +  ' WITH STEP :',I3,' FOR D.O.F. :',I3)
  220 FORMAT('   BLOCAGE TYPE :',I3,' : NOEUD :',I6,' , D.L. :',I3,
     +  ' A : ',I3,' PAR PAS DE :',I3)
  221 FORMAT('   CLAMPING TYPE :',I3,' : NODE :',I6,' , FROM D.O.F. :',
     +   I3,' TO : ',I3,' WITH STEP :',I3)
  230 FORMAT('   BLOCAGE TYPE :',I3,' : NOEUDS :',I6,' A :',I6,
     +  ' PAR PAS DE :',I6,'  D.L. :',I3,' A :',I3,' PAR PAS DE :',I3)
  231 FORMAT('   CLAMPING TYPE :',I3,' FROM NODE :',I6,' TO :',I6,
     +  ' WITH STEP :',I6,' FROM D.O.F. :',I3,' TO :',I3,' WITH STEP :'
     +  ,I3)
  300 FORMAT(7X,A13,' : ',2E15.7)
  310 FORMAT(7X,A13,' : ',2D25.17)
  320 FORMAT(' NOMBRE DE TERMES :',I6)
  321 FORMAT(' NUMBER OF TERMS  :',I6)
  400 FORMAT(' TERME ',I6,' NOEUD',I6,' D.L.',I3,' COEFFICIENT ',2E15.7)
  401 FORMAT(' TERM  ',I6,' NODE',I6,' D.O.F.',I3,' COEFFICIENT',2E15.7)
  410 FORMAT(' TERME ',I6,' NOEUD',I6,' D.L.',I3,' COEFFICIENT ',2D25.17
     +)
  411 FORMAT(' TERM ',I6,' NODE',I6,' D.O.F.',I3,' COEFFICIENT ',2D25.17
     +)
  500 FORMAT('   SECOND MEMBRE DE LA COMBINAISON :',2E15.7)
  501 FORMAT('   RIGHT HAND SIDE OF THE COMBINATION :',2E15.7)
  510 FORMAT('   SECOND MEMBRE DE LA COMBINAISON :',2D25.17)
  511 FORMAT('   RIGHT HAND SIDE OF THE COMBINATION :',2D25.17)
C
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
C     ---   TABLEAUX BDCL3 ET BDCL4   ---
      NTYB   = M(IABDC2)
      NCART  = M(IABDC2+1)
      NCART1 = MIN(10,NCART)
      IF( IMPR .GE. 9 ) NCART1 = NCART
      NCLRL  = M(IABDC2+2)
      NCLRL1 = MIN(10,NCLRL)
      IF( IMPR .GE. 6) NCLRL1 = NCLRL
      NOPFI  = M(IABDC2+3)
      CALL TYPMOT(NTYB,NBREMO)
      KK = ILANG + 1
      NAME(1) = ' TABLEAUX    '
      NAME(2) = ' TABLE       '
      IF ( NCART .GT. 0 ) THEN
         IAB3 = IABDC3
         IA4  = IABDC4
         WRITE (IMPRIM,100) NAME(KK),'B D C 3','B D C 4'
C
C        CARTES DE TYPE 1 A 4 : U=ALPHA
C
   13    DO 14 J=1,NCART
            IF(NOPFI.EQ.1)READ(NFBDCL)LE,L3,(M(IABDC3-1+I),I=1,L3),
     +              L4,(M(IABDC4-1+I),I=1,L4)
            IF( J .LE. NCART1 ) GO TO 130
            IF( NOPFI .EQ. 1 ) GO TO 14
            GO TO 11
  130       CONTINUE
            NTYCAR = M(IAB3)
C
C           AIGUILLAGE SUIVANT LE TYPE DE LA CARTE
C           --------------------------------------
            IF ( NTYCAR .EQ. 1 ) THEN
               IF ( ILANG.EQ.1 ) THEN
                  WRITE (IMPRIM,201) (M(IAB3-1+I),I=1,3)
               ELSE
                  WRITE (IMPRIM,200) (M(IAB3-1+I),I=1,3)
               END IF
               L3 = 3
            ELSE IF ( NTYCAR .EQ. 2 ) THEN
               IF ( ILANG.EQ.1 ) THEN
                  WRITE (IMPRIM,211) (M(IAB3-1+I),I=1,5)
               ELSE
                  WRITE (IMPRIM,210) (M(IAB3-1+I),I=1,5)
               END IF
               L3 = 5
            ELSE IF ( NTYCAR .EQ. 3 ) THEN
               IF ( ILANG.EQ.1 ) THEN
                  WRITE (IMPRIM,221) (M(IAB3-1+I),I=1,5)
               ELSE
                  WRITE (IMPRIM,220) (M(IAB3-1+I),I=1,5)
               END IF
               L3 = 5
            ELSE IF ( NTYCAR .EQ. 4 ) THEN
               IF ( ILANG.EQ.1 ) THEN
                  WRITE (IMPRIM,231) (M(IAB3-1+I),I=1,7)
               ELSE
                  WRITE (IMPRIM,230) (M(IAB3-1+I),I=1,7)
               END IF
               L3 = 7
            END IF
C
C           AIGUILLAGE SUIVANT LE TYPE DE LA VALEUR A BLOQUER
C           -------------------------------------------------
            NAME(3) = '  A LA VALEUR'
            NAME(4) = '  AT VALUE   '
            GOTO (50,51,50,50,52,53,54),NTYB
   51       L  = 1
            L4 = 1
   55       IAD4 = IA4-1
            KK2=KK+2
            WRITE (IMPRIM,300) NAME(KK2),(XM(IAD4+I),I=1,L4)
            GOTO 50
   52       L  = 2
            L4 = 1
   56       IAD4 = (IA4-1)/2
            KK2=KK+2
            WRITE (IMPRIM,310) NAME(KK2),(DM(IAD4+I),I=1,L4)
            GOTO 50
   53       L4 = 2
            L  = 2
            GOTO 55
   54       L  = 4
            L4 = 2
            GOTO 56
C
C          INCREMENTATION DANS LES TABLEAUX NBDC3, NBDC4
C          ---------------------------------------------
   50       IF( NOPFI .EQ. 1) GOTO 14
            IAB3 = IAB3+L3
            IA4  = IA4+L
   14    CONTINUE
      END IF
C
C        LES RELATIONS LINEAIRES  TABLEAUX BDCL5 ET BDCL6
C        ------------------------------------------------
   11 IF ( NCLRL .LE. 0 ) RETURN
      IA3 = IABDC5
      IA4 = IABDC6
      WRITE (IMPRIM,100) NAME(KK),'B D C 5','B D C 6'
      DO 18 IREAD=1,NCLRL
         IF(IREAD.GT.NCLRL1) RETURN
         IF(NOPFI.EQ.1)READ(NFBDCL)LE,L3,(M(IABDC5-1+I),I=1,L3),
     +                 L4,(M(IABDC6-1+I),I=1,L4)
         N = M(IA3)
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,321) N
         ELSE
            WRITE (IMPRIM,320) N
         END IF
C
C    AIGUILLAGE SUIVANT LE TYPE DES COEFFICIENTS
C    -------------------------------------------
         GOTO (70,71,70,70,72,73,74),NTYB
C
   71    L = 1
   75    DO 91 J=1,N
            J1 = J-1
            IF ( ILANG.EQ.1 ) THEN
               WRITE (IMPRIM,401) J,(M(IA3+I+2*J1),I=1,2),
     +         (XM(IA4+I+J1*L),I=1,L)
            ELSE
               WRITE (IMPRIM,400) J,(M(IA3+I+2*J1),I=1,2),
     +         (XM(IA4+I+J1*L),I=1,L)
            END IF
   91    CONTINUE
         GOTO 70
C
   72    L = 1
   76    IAD4=(IA4-1)/2+L
         DO 92 J=1,N
            J1 = J-1
            IF ( ILANG.EQ.1 ) THEN
               WRITE (IMPRIM,411) J,(M(IA3+I+2*J1),I=1,2),
     +         (DM(IAD4+I+J1*L),I=1,L)
            ELSE
               WRITE (IMPRIM,410) J,(M(IA3+I+2*J1),I=1,2),
     +         (DM(IAD4+I+J1*L),I=1,L)
            END IF
   92    CONTINUE
         GOTO 70
C
   73    L = 2
         GOTO 75
C
   74    L = 2
         GOTO 76
C
C      AIGUILLAGE SUIVANT LE TYPE DES COEFFICIENTS
C      -------------------------------------------
   70    GOTO(87,83,87,87,84,85,86),NTYB
   83    L = 1
   88    IF ( ILANG.EQ.1 ) THEN
           WRITE (IMPRIM,501) (XM(IA4-1+I),I=1,L)
         ELSE
           WRITE (IMPRIM,500) (XM(IA4-1+I),I=1,L)
         END IF
         GOTO 87
C
   84    L = 1
   89    IAD4 = (IA4-1)/2
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,511) (DM(IAD4+I),I=1,L)
         ELSE
            WRITE (IMPRIM,510) (DM(IAD4+I),I=1,L)
         END IF
         GOTO 87
C
   85    L = 2
         GOTO 88
C
   86    L = 2
         GOTO 89
C
C    INCREMENTATION DANS LES TABLEAUX NBDC5, NBDC6
C    ---------------------------------------------
   87    IF( NOPFI .EQ. 1 )GOTO 18
         IA3 = IA3+(1+2*N)
         IA4 = IA4+NBREMO*(N+1)
   18 CONTINUE
   15 RETURN
      END
