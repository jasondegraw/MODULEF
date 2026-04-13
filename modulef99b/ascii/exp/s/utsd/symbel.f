      SUBROUTINE SYMBEL(M,DM,NF1,NI1,NF2,NI2,NDIM,AA,BB,CC,DD)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  SYMETRIE TRIDIM PAR RAPPORT A UN PLAN D UNE S.D. B
C  ---    SYMETRIE BIDIM  PAR RAPPORT A UNE DROITE D UNE S.D. B
C  LIMITES :   PROBLEME ELASTIQUE
C  -------     LES D.L. SONT DES DEPLACEMENTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C   M,DM        : SUPER TABLEAU M
C   NF1(2),NI1(2) : NUMERO ET NIVEAU DE LA S.D.E. (S.D.S.) B
C   NDIM        : DIMENSION DE L ESPACE
C   AA,BB,CC,DD : EQUATION  DU PLAN
C   AA,BB,CC    : EQUATION DE LA DROITE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : P.L. GEORGE  INRIA DECEMBRE 1986
C  ...................................................................
      DOUBLE PRECISION DM(*)
      DIMENSION M(*),NZB(16)
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)
      EQUIVALENCE (NEB,NZB(1))
  100 FORMAT(1X,71('&')/' MODULE SYMBEL : ',20A4/1X,71('&'))
  110 FORMAT('  DROITE DE SYMETRIE : A*X+B*Y+C=0.'/2X,17('-')/
     +       '     A B ET C : ',3(G15.7,2X))
  210 FORMAT('  SYMMETRY LINE      : A*X+B*Y+C=0.'/2X,17('-')/
     +       '     A B AND C : ',3(G15.7,2X))
  130 FORMAT('  PLAN DE SYMETRIE : A*X+B*Y+C*Z+D=0.'/2X,15('-')/
     +       '     A B C ET D : ',4(G15.7,2X))
  230 FORMAT('  SYMMETRY PLANE   : A*X+B*Y+C*Z+D=0.'/2X,15('-')/
     +       '     A B C AND D : ',4(G15.7,2X))
  140 FORMAT(' %% MODULE SYMBEL : CAS NON TRAITE . STOP ')
  240 FORMAT(' %% MODULE SYMBEL : NOT AVAILABLE CASE . STOP ')
  150 FORMAT(1X,71('&')/' FIN DU MODULE SYMBEL '/1X,71('&'))
  250 FORMAT(1X,71('&')/' END OF MODULE SYMBEL '/1X,71('&'))
C
      IMPRIM = IINFO('IMPRIMANTE')
      ILANG  = IINFO('LANGUE')
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,100) NTITRE
      CALL SDREST(M,'B   ',NF1,NI1,NZB,16,NCB1,ICB1)
C
C  EN VUE DE LA SAUVEGARDE
C
      IF ( NI2 .NE. NI1 ) THEN
         CALL COPISD(M,'B   ',5,NI1,NCB1,ICB1,NI2,NCB2,ICB2)
         CALL INICSD(M,'B   ',NI2,NZB,16,NCB2,ICB2)
      ELSE
         NCB2 = NCB1
         ICB2 = ICB1
      END IF
C
      M(IAB0+29) = NI2
C
      NTYT  = M(IAB2)
      IER = 0
      IF ( NTYT .NE. 5 ) IER = 1
      NDSM  = M(IAB2+2)
      NBLOC = M(IAB2+5)
      IF ( NBLOC .NE. 1 ) IER = 1
      NOE   = M(IAB2+6)
      NPAGE = M(IAB2+7)
      ND    = M(IAB2+8)
      IF ( ND .EQ. 0 ) IER = 1
      IF ( IER .EQ. 1 ) THEN
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,240)
         ELSE
            WRITE (IMPRIM,140)
         END IF
         STOP
      END IF
C
C  SAUVEGARDE DE LA S.D.S ( TABLEAUX 0 1 2 3 )
C
      CALL SDSAUV(M,'B   ',NF2,NI2,NZB,16,NCB2,ICB2,NMNOP)
C
C  MODIFICATION DU TABLEAU DES  SOLUTIONS ( DEPLACEMENT ) (NB4)
C
      IF ( NDIM .EQ. 2 ) THEN
         IF ( IMPRE .GT. 1 ) THEN
            IF ( ILANG.EQ.1 ) THEN
               WRITE (IMPRIM,210) AA,BB,CC
            ELSE
               WRITE (IMPRIM,110) AA,BB,CC
            END IF
         END IF
         DELTA = AA*AA + BB*BB
         DO 5 K=1,NPAGE
            READ (NF1) LE,(M(IAB4+I-1),I=1,LE)
            DO 4 J=1,NOE
               DO 3 L=1,NDSM
                  IAD  = (IAB4-1)/2 +ND*NDSM*(J-1) + L
                  IAD1 = IAD + NDSM
                  FF0  = AA*DM(IAD) + BB*DM(IAD1)
                  FSD  = -2.*FF0/DELTA
                  DM(IAD)   = DM(IAD)   +  AA*FSD
                  DM(IAD1)  = DM(IAD1)  +  BB*FSD
    3          CONTINUE
    4       CONTINUE
           WRITE (NF2) LB4,(M(IAB4+I-1),I=1,LB4)
    5    CONTINUE
      ELSE
         IF( IMPRE .GT. 1 ) THEN
            IF ( ILANG.EQ.1 ) THEN
               WRITE (IMPRIM,230) AA,BB,CC,DD
            ELSE
               WRITE (IMPRIM,130) AA,BB,CC,DD
            END IF
         END IF
         DELTA = AA*AA + BB*BB + CC*CC
         DO 9 K=1,NPAGE
            READ (NF1) LE,(M(IAB4+I-1),I=1,LE)
            DO 8 J=1,NOE
               DO 7 L=1,NDSM
                  IAD  = (IAB4-1)/2 + ND*NDSM*(J-1) + L
                  IAD1 = IAD + NDSM
                  IAD2 = IAD1 + NDSM
                  FF0  = AA*DM(IAD) + BB*DM(IAD1) + CC*DM(IAD2) + DD
                  FSD  = -2.*FF0/DELTA
                  DM(IAD)   = DM(IAD)   + AA*FSD
                  DM(IAD1)  = DM(IAD1)  + BB*FSD
                  DM(IAD2)  = DM(IAD2)  + CC*FSD
    7          CONTINUE
    8       CONTINUE
            WRITE (NF2) LB4,(M(IAB4+I-1),I=1,LB4)
    9    CONTINUE
      END IF
      IF (IMPRE .NE. 0) THEN
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,250)
         ELSE
            WRITE (IMPRIM,150)
         END IF
       END IF
      END
