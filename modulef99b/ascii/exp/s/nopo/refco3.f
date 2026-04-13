      SUBROUTINE REFCO3(NE1,NP1,NTPOC1,NTPOC,NE2,NP2,NBPOC,NOP51,
     +           NOP52,IOPT,NREFP1,NREFP2,IREPA1,IREPA2,IREPF1,IREPF2,
     +       ITR1,ITR2,IREPP,NE1RP,NE2RP,NE1RA,NE2RA,NE1RF,NE2RF,LTAB)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : LE PROBLEME DES REFERENCES DES ITEMS COMMUNS
C  ---   CAS 3D
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION NTPOC(*),NTPOC1(*),NOP51(*),NOP52(*),
     +     NREFP1(*),NREFP2(*),IREPP(*),ITR1(LTAB),ITR2(LTAB),
     +     IREPA1(3,LTAB),IREPA2(3,LTAB),IREPF1(3,LTAB),IREPF2(3,LTAB)
      DIMENSION NOPO(20),INDIC(100),IFARET(2,12,2:9),NLF(4,6,5:7),
     +          NBSFE(6,5:7),JNDIC(100),NUTRFA(4),NBP1(4),NBP2(4)
C     ---  IFARET : EXTREMITES DES ARETES ( SEGMENT , TRIANGLE ... )
      DATA IFARET/ 1, 2,  22*0,
     +             1, 2,  2, 3,  3, 1, 18*0,
     +             1, 2,  2, 3,  3, 4,  4, 1, 16*0,
     +             1, 2,  2, 3,  3, 1,  1, 4,  2, 4,  3, 4, 12*0,
     +             1, 2,  2, 3,  3, 1,  1, 4,  2, 5,  3, 6,  4, 5,
     +             5, 6,  6, 4, 6*0,
     +             1, 2,  2, 3,  3, 4,  4, 1,  1, 5,  2, 6,  3, 7,
     +             4, 8,  5, 6,  6, 7,  7, 8,  8, 5,
     +             24*0,
     +             1, 2,  2, 3,  20*0/
C     ---  NLF  : EXTREMITES DES FACES ( TETRAEDRE ... )
      DATA NLF /1,3,2,0, 1,4,3,0, 1,2,4,0, 2,3,4,0, 8*0,
     +          1,3,2,0, 1,4,6,3, 1,2,5,4, 4,5,6,0, 2,3,6,5, 4*0,
     +          1,4,3,2, 1,5,8,4, 1,2,6,5, 5,6,7,8, 2,3,7,6, 3,4,8,7/
C     ---  NBSFE  : NOMBRE DE POINTS PAR FACE
      DATA NBSFE/ 3, 3, 3, 3, 0, 0,    3, 4, 4, 3, 4, 0,  6*4/
  200 FORMAT('  P1 : ',I6,' ET P2 : ',I6,' RECOLLES , ',
     +       'REFERENCE A ZERO ')
  210 FORMAT('  P1 : ',I6,' ET P2 : ',I6,' NON RECOLLES , ',
     +       'REFERENCE DIFFERENTE')
  220 FORMAT('  A1 : ',I6,' - ',I6,' REF(',I6,')  ET  A2 : ',I6,' - ',
     +       I6,' REF(',I6,')  RECOLLEES , REFERENCE MISE A ZERO ')
  230 FORMAT('  A1 : ',I6,' - ',I6,' REF(',I6,')  ET  A2 : ',I6,' - ',
     +       I6,' REF(',I6,')  NON RECOLLEES , REFERENCES DIFFERENTES ')
  240 FORMAT(' POINTS ',I6,I6,' COMMUNS, MAIS ARETE (A1) NON COMMUNE',
     +       ' (VOIR UNE DES ARETES EST INTERNE)')
  250 FORMAT(/' NOMBRE DE SOMMETS CONFONDUS GEOMETRIQUEMENT   : ',I6/
     +       ' NOMBRE DE SOMMETS CONFONDUS EFFECTIVEMENT     : ',I6/
     +       ' NOMBRE DE SOMMETS CONFONDUS REJETTES          : ',I6/)
  260 FORMAT(/' NOMBRE D''ARETES CONFONDUES GEOMETRIQUEMENT    : ',I6/
     +       ' NOMBRE D''ARETES CONFONDUES EFFECTIVEMENT      : ',I6/
     +       ' NOMBRE D''ARETES CONFONDUES REJETTEES          : ',I6/)
  270 FORMAT(/' NOMBRE DE TROUS DUS AU RECOLLEMENT            : ',I6/)
  280 FORMAT('  F1 : ',I6,' - ',I6,' - ',I6,' REF(',I6,')  ET  F2 : ',
     +       I6,' - ',I6,' - ',I6, ' REF(',I6,
     +       ')   RECOLLEES , REFERENCE A ZERO ')
  290 FORMAT('  F1 : ',I6,' - ',I6,' - ',I6,' REF(',I6,')  ET  F2 : ',
     +       I6,' - ',I6,' - ',I6, ' REF(',I6,
     +       ')   NON RECOLLEES , REFERENCES DIFFERENTES ')
  300 FORMAT('POINTS COMMUNS MAIS FACE (F1) NON COMMUNE : ',4I6)
  310 FORMAT(/,' NOMBRE DE FACES CONFONDUES GEOMETRIQUEMENT    : ',I6/
     +         ' NOMBRE DE FACES CONFONDUES EFFECTIVEMENT      : ',I6/
     +         ' NOMBRE DE FACES CONFONDUES REJETTEES          : ',I6/)
  320 FORMAT(/' RESULTATS DU RECOLLEMENT :'/
     +       ' NOMBRE DE POINTS RECONNUS IDENTIQUES  : ',I6,/,
     +       ' NOMBRE D''ARETES RECONNUES IDENTIQUES  : ',I6,/,
     +       ' NOMBRE DE FACES RECONNUES IDENTIQUES  : ',I6)
  330 FORMAT(' NOMBRE DE TROUS + NOMBRE MAXIMUN DE COMPOSANTES',
     +       ' CONNEXES DES MAILLAGES D''ENTREES : ',I6/)
  400 FORMAT(' %% ERREUR REFCO3 : TAILLE DE M INSUFFISANTE ')
  401 FORMAT(' %% ERREUR REFCO3 : LE MAILLAGE : ,',I6,' EST FAUX'/
     +       '    UNE MEME ARETE A DES REFERENCES DIFFERENTES ')
  402 FORMAT(' %% ERREUR REFCO3 : LE MAILLAGE : ,',I6,' EST FAUX'/
     +       '    UNE MEME FACE APPARTIENT A PLUS DE DEUX ELEMENTS ')
  500 FORMAT(/' REFCO3 : LE MAILLAGE 1 CONTIENT ',I6,' FACES INTERNES',
     +      ' AYANT LEURS SOMMETS SUR LA PEAU EXTERIEURE')
  501 FORMAT(' REFCO3 : LE MAILLAGE 2 CONTIENT ',I6,' FACES INTERNES',
     +      ' AYANT LEURS SOMMETS SUR LA PEAU EXTERIEURE'/)
  503 FORMAT(' MAILLAGE ',I2,' UNE FACE INTERNE:',4I6)
  504 FORMAT(/' REFCO3 : LE MAILLAGE 1 CONTIENT ',I6,' ARETES INTERNES',
     +      ' AYANT LEURS SOMMETS SUR LA PEAU EXTERIEURE')
  505 FORMAT(' REFCO3 : LE MAILLAGE 2 CONTIENT ',I6,' ARETES INTERNES',
     +      ' AYANT LEURS SOMMETS SUR LA PEAU EXTERIEURE'/)
  506 FORMAT(/' REFCO3 :  MAILLAGE :',I2,' LA FACE :',3I6,/,
     +        '                       N''EST PAS RECOLLEE'/)
  507 FORMAT(/' REFCO3 :',I6,' FACES RECOLLEES MAIS REFERENCES ',
     +                                           'MISES A 0')
  508 FORMAT(/' REFCO3 :',I6,' ARETES RECOLLEES MAIS REFERENCES ',
     +                                           'MISES A 0'//)
      IMPRIM = IINFO('I')
      IMPRE = IINFO('BAVARD')
C
C      CHERCHER LES ELEMENTS SUSCEPTIBLES DE MODIFICATIONS
C      ---------------------------------------------------
C      ILS ONT AU MOINS UN POINT COMMUN ------------------
      CALL RENUEL(NE1,NTPOC1,NOP51,NE2,NTPOC,NOP52,IREPP,NE1RP,NE2RP)
      NCOPNP = 1
C
C      ---   MAILLAGE 1 :
C      STOCKER REFERENCES POINTS RECOLLABLES ET ARETES RECOLLABLES
C      -----------------------------------------------------------
      NCODE  = MAX(NP1,NP2) + 1
      IARET  = 0
      IAFACE = 0
      DO 5 I=1,NE1RP
         IAIN = IREPP(I)
         IA = IAIN
         CALL CLNOIA(NCOPNP,NOP51,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
         NARET = NBARET(NCGE)
         NFACE = NBFACE(NCGE)
C        ---   REFERENCE DES POINTS : KFLAG COMPTE LES POINTS COMMUNS
         KFLAG = 0
         DO 1 J=1,NPO
            IPOI = NOPO(J)
            IF ( IAS .EQ. 0 ) THEN
               NREFS = 0
            ELSE
               NREFS = NOP51(IAS+J-1)
            END IF
            NREFP1(IPOI) = NREFS
            IF ( NTPOC1(IPOI) .NE. 0 ) THEN
C              --- INDIC(J) = 1 SI J EST COMMUN , 0 SINON
               INDIC(J) = 1
               KFLAG = KFLAG + 1
            ELSE
               INDIC(J) = 0
            END IF
    1    CONTINUE
C        ---   LES ARETES COMMUNES : KFLAG COMPTEUR D'ARETES COMMUNES
         IF ( KFLAG .LE. 1 ) GO TO 5
         KFLAG = 0
         DO 2 J=1,NARET
            NS1 = IFARET(1,J,NCGE)
            NS2 = IFARET(2,J,NCGE)
            JNDIC(J) = 0
            IF ( INDIC(NS1)* INDIC(NS2) .EQ. 1  ) THEN
               KFLAG = KFLAG + 1
               IARET = IARET + 1
               JNDIC(J) = 1
               IF ( IARET .GT. LTAB ) THEN
                  WRITE (IMPRIM,400)
                  STOP
               END IF
               NS1 = NOPO(NS1)
               NS2 = NOPO(NS2)
               IF ( IAR .EQ. 0 ) THEN
                  NREFA = 0
               ELSE
                  NREFA = NOP51(IAR+J-1)
               END IF
               IREPA1(1,IARET) = IAIN
               IREPA1(2,IARET) = J
               IREPA1(3,IARET) = NREFA
               ITR1(IARET) = MIN(NS1,NS2) + NCODE * MAX(NS1,NS2)
            END IF
    2    CONTINUE
C        ---   FACES COMMUNES :
         IF ( KFLAG .LT. 1 ) GO TO 5
         DO 4 J=1,NFACE
            NPFACE = NBSFE(J,NCGE)
            KFLAG = 0
            DO 3 K=1,NPFACE
               IF ( INDIC(NLF(K,J,NCGE)) .EQ. 1 ) THEN
                  KFLAG = KFLAG + 1
               END IF
    3       CONTINUE
            IF ( KFLAG .EQ. NPFACE ) THEN
               IAFACE = IAFACE + 1
               IREPF1(1,IAFACE) = IAIN
               IREPF1(2,IAFACE) = J
               IF ( IAF .EQ. 0 ) THEN
                  NREFF = 0
               ELSE
                  NREFF = NOP51(IAF+J-1)
               END IF
               IREPF1(3,IAFACE) = NREFF
            END IF
    4    CONTINUE
    5 CONTINUE
      IARET1 = IARET
      IAFAC1 = IAFACE
C
C      ---   MAILLAGE 2 :
C      STOCKER REFERENCES POINTS RECOLLABLES ET ARETES RECOLLABLES
C      -----------------------------------------------------------
      DO 10 J=1,NP2
         NREFP2(J) = 0
   10 CONTINUE
      IMOD   = 0
      IARET  = 0
      IAFACE = 0
      DO 16 I=1,NE2RP
         IAIN = IREPP(I+NE1RP)
         IA = IAIN
         CALL CLNOIA(NCOPNP,NOP52,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
         NARET = NBARET(NCGE)
         NFACE = NBFACE(NCGE)
C        ---   REFERENCE DES POINTS :
         KFLAG = 0
         DO 11 J=1,NPO
            IPOI = NOPO(J)
            IF ( IAS .EQ. 0 ) THEN
               NREFS = 0
            ELSE
               NREFS = NOP52(IAS+J-1)
            END IF
            IN1 = NTPOC(IPOI)
            IF ( IN1 .NE. 0 )  THEN
               IREF1 = NREFP1(IN1)
               IREF2 = NREFS
               IF ( IREF1 .NE. IREF2 ) THEN
                  IF ( IOPT .EQ. 0 ) THEN
                     NREFP1(IN1) = 0
                     NREFP2(IPOI) = - IN1
                  ELSE
                     NTPOC(IPOI) = 0
                     NREFP2(IPOI) = IN1
                     NTPOC1(IN1) = 0
                  END IF
               END IF
            END IF
            IF ( NTPOC(IPOI) .NE. 0 ) THEN
               INDIC(J) = 1
               KFLAG = KFLAG + 1
            ELSE
               INDIC(J) = 0
            END IF
   11    CONTINUE
C        ---   CHERCHER LES ARETES COMMUNES :
         IF ( KFLAG .LE. 1 ) GO TO 15
         KFLAG = 0
         DO 12 J=1,NARET
            NS1 = IFARET(1,J,NCGE)
            NS2 = IFARET(2,J,NCGE)
            JNDIC(J) = 0
            IF ( INDIC(NS1)* INDIC(NS2) .EQ. 1  ) THEN
               IARET = IARET + 1
               KFLAG = KFLAG + 1
               JNDIC(J) = 1
               IF ( IARET .GT. LTAB ) THEN
                  WRITE (IMPRIM,400)
                  STOP
               END IF
               NS1 = NTPOC( NOPO(NS1) )
               NS2 = NTPOC( NOPO(NS2) )
               IF ( IAR .EQ. 0 ) THEN
                  NREFS = 0
               ELSE
                  NREFS = NOP52(IAR+J-1)
               END IF
               IREPA2(1,IARET) = IAIN
               IREPA2(2,IARET) = J
               IREPA2(3,IARET) = NREFS
               ITR2(IARET) = MIN(NS1,NS2) + NCODE * MAX(NS1,NS2)
            END IF
   12    CONTINUE
C        ---   FACES COMMUNES :
         IF ( KFLAG .LT. 1 ) GO TO 15
         DO 14 J=1,NFACE
            NPFACE = NBSFE(J,NCGE)
            KFLAG = 0
            DO 13 K=1,NPFACE
               IF ( INDIC(NLF(K,J,NCGE)) .EQ. 1 ) THEN
                  KFLAG = KFLAG + 1
               END IF
   13       CONTINUE
            IF ( KFLAG .EQ. NPFACE ) THEN
               IAFACE = IAFACE + 1
               IREPF2(1,IAFACE) = IAIN
               IREPF2(2,IAFACE) = J
               IF ( IAF .EQ. 0 ) THEN
                  NREFF = 0
               ELSE
                  NREFF = NOP52(IAF+J-1)
               END IF
               IREPF2(3,IAFACE) = NREFF
            END IF
   14    CONTINUE
   15    CONTINUE
         IF ( KFLAG .EQ. 0 ) THEN
C           ---   ELEMENT NON MODIFIABLE   ---
            IMOD = IMOD + 1
            IREPP(I+NE1RP) = 0
         END IF
   16 CONTINUE
      IARET2 = IARET
      IAFAC2 = IAFACE
C  -------------------------------------------------------------------
C      COMPRESSION DE IREPP ( MAILLAGE 2 )
C  -------------------------------------------------------------------
      IF ( IMOD .NE. 0 ) THEN
         LONG = 0
         DO 20 I=1,NE2RP
            JJ = I + NE1RP
            IF ( IREPP(JJ) .NE. 0 ) THEN
               LONG = LONG + 1
               IREPP(NE1RP + LONG ) = IREPP(JJ)
            END IF
   20    CONTINUE
         NE2RP = LONG
      END IF
C  -------------------------------------------------------------------
C      LES POINTS COMMUNS ( IMPRESSION )
C  -------------------------------------------------------------------
C      NBPORE = 0     OPTIM
      NBPONR = 0
      DO 21 I2=1,NP2
         I1 = NREFP2(I2)
         IF ( I1 .EQ. 0 ) THEN
C            --- POINT NON COMMUN   ---
             GO TO 21
         ELSE IF ( I1  .LT. 0 ) THEN
C            --- POINT COMMUN RESTANT COMMUN , REF MISE A 0   ---
C             NBPORE = NBPORE + 1
             IF ( IMPRE .GE. 5 ) WRITE (IMPRIM,200) ABS(I1),I2
         ELSE
C            --- POINT COMMUN DEVENANT NON COMMUN CAR REF     ---
             NBPONR = NBPONR + 1
             IF ( IMPRE .GE. 5 ) WRITE (IMPRIM,210) I1,I2
         END IF
   21 CONTINUE
      IF ( IMPRE .GT. 2 ) THEN
         WRITE (IMPRIM,250) NBPOC,NBPOC-NBPONR,NBPONR
      END IF
      NBPOC = NBPOC - NBPONR
C  -------------------------------------------------------------------
C  ---              LES ARETES COMMUNES ET LEUR REFERENCE          ---
C  -------------------------------------------------------------------
C     ---   TRIER ITR1   ---
      IF ( IARET1 .GT. 1 ) THEN
         CALL TRIRE3(ITR1,IREPA1,IARET1)
      END IF
C     ---   TRIER ITR2   ---
      IF ( IARET2 .GT. 1 ) THEN
         CALL TRIRE3(ITR2,IREPA2,IARET2)
      END IF
C
C      ---   IDENTIFICATION DES ARETES   ---
C
      NBARRE  = 0
      NBANRR  = 0
      NBARC   = 0
      NAINT1  = 0
      NAINT2  = 0
      J = 1
      I = 1
      IRA0 = 0
   40 CONTINUE
C     BOUCLE I SUR ARETE 2 ET J SUR ARETE 1 :
      IF ( I .GT. IARET2 ) GO TO 50
         MULT2 = 1
         NCOD2 = ITR2(I)
C        --- POUR LES ARETES EN DOUBLE :
   41    CONTINUE
         IF ( I+MULT2 .LE. IARET2 ) THEN
            NCOD3 = ITR2(I+MULT2)
            IF ( NCOD2 .EQ. NCOD3 ) THEN
               MULT2 = MULT2 + 1
               GO TO 41
            END IF
         END IF
C        --- VERIFIER QUE LES MULT2 ARETES SONT OK ( REFERENCE )
         IA1  = I
         IREF2 = IREPA2(3,IA1)
         IF ( MULT2 .GT. 1 ) THEN
            DO 42 K=1,MULT2-1
               IA2   = I+K
               NREF2 = IREPA2(3,IA2)
               IF ( NREF2 .NE. IREF2 ) THEN
                  WRITE (IMPRIM,401) 2
               END IF
   42       CONTINUE
         END IF
C        --- LE BLOC DES MULT2 ARETES EST OK : PASSAGE AU MAILLAGE 1
         IF ( J .GT. IARET1 ) GO TO 50
         MULT1 = 1
         NCOD1 = ITR1(J)
C        --- POUR LES ARETES EN DOUBLE :
   43    CONTINUE
         IF ( J+MULT1 .LE. IARET1 ) THEN
            NCOD3 = ITR1(MULT1+J)
            IF ( NCOD1 .EQ. NCOD3 ) THEN
               MULT1 = MULT1 + 1
               GO TO 43
            END IF
         END IF
C        --- VERIFIER QUE LES MULT1 ARETES SONT OK ( REFERENCE )
         IA1  = J
         IREF1 = IREPA1(3,IA1)
         IF ( MULT1 .GT. 1 ) THEN
            DO 44 K=1,MULT1-1
               IA2   = J+K
               NREF2 = IREPA1(3,IA2)
               IF ( NREF2 .NE. IREF1 ) THEN
                  WRITE (IMPRIM,401) 1
               END IF
   44       CONTINUE
         END IF
C        --- LE BLOC DES MULT1 ARETES EST OK : COMPARAISON
         IF ( NCOD1 .EQ. NCOD2 ) THEN
C        ---   ARETE COMMUNE   ---
            NBARC = NBARC + 1
            IEX2M1 = NCOD1 / NCODE
            IEX1M1 = NCOD1 - IEX2M1 * NCODE
            IEX2M2 = NTPOC1(IEX2M1)
            IEX1M2 = NTPOC1(IEX1M1)
            IF ( IREF1 .NE. IREF2 ) THEN
               IF ( IOPT .EQ. 0 ) THEN
                  IRA0 = IRA0 + 1
                 IF(IMPRE.GT.8.OR.IMPRE.LT.0) WRITE (IMPRIM,220)
     +                   IEX1M1,IEX2M1,IREF1,IEX1M2,IEX2M2,IREF2
C                 ---  REFERENCE ARETES RECOLLEES MISE A ZERO :
                  DO 45 K=1,MULT1
                     IA1 = J+K-1
                     IREPA1(3,IA1) = -100
   45             CONTINUE
                  DO 46 K=1,MULT2
                     IA2 = K+I-1
                     IREPA2(3,IA2) = -100
   46             CONTINUE
                  NBARRE = NBARRE + 1
               ELSE
                  IF(IMPRE.GT.8.OR.IMPRE.LT.0) WRITE (IMPRIM,230)
     +                    IEX1M1,IEX2M1,IREF1,IEX1M2,IEX2M2,IREF2
                  NBANRR = NBANRR + 1
               END IF
            ELSE
               NBARRE = NBARRE + 1
            END IF
            I = I + MULT2
            J = J + MULT1
         ELSE
C        ---   ARETE NON COMMUNE  ( AU MEME RANG )  ---
           IF ( NCOD2 .GT. NCOD1 ) THEN
             NAINT1 = NAINT1 + 1
             J = J + MULT1
             IF(IMPRE.LT.0.OR.IMPRE.GT.8)THEN
C             ---   ARETE NON COMMUNE : UN TROU DANS LE RECOLLEMENT
C             - OU ARETE INTERNE ET NON FRONTALIERE
               IEX2M2 = NCOD1 / NCODE
               IEX1M2 = NCOD1 - IEX2M2 * NCODE
               WRITE (IMPRIM,240) IEX1M2,IEX2M2
             ENDIF
           ELSE
C             ---   ARETE NON COMMUNE : UN TROU DANS LE RECOLLEMENT
C             - OU ARETE INTERNE ET NON FRONTALIERE
             NAINT2 = NAINT2 + 1
              I = I + MULT2
              IF(IMPRE.LT.0.OR.IMPRE.GT.8)THEN
              IEX2M2 = NCOD2 / NCODE
              IEX1M2 = NCOD2 - IEX2M2 * NCODE
              WRITE (IMPRIM,240) IEX1M2,IEX2M2
             ENDIF
           END IF
         END IF
      GO TO 40
   50 CONTINUE
      IF(NAINT1.NE.0)WRITE(IMPRIM,504)NAINT1
      IF(NAINT2.NE.0)WRITE(IMPRIM,505)NAINT2
      IF(IMPRE.GE.2.AND.IRA0.GT.0)WRITE(IMPRIM,508) IRA0
C     ---  LES ARETES MODIFIEES   ---
      NE1RA = 0
      DO 61 I=1,IARET1
         ITEST = IREPA1(3,I)
         IF ( ITEST .EQ. -100 ) THEN
            NE1RA = NE1RA + 1
            IREPA1(1,NE1RA) = IREPA1(1,I)
            IREPA1(2,NE1RA) = IREPA1(2,I)
         END IF
   61 CONTINUE
      NE2RA = 0
      DO 62 I=1,IARET2
         ITEST = IREPA2(3,I)
         IF ( ITEST .EQ. -100 ) THEN
            NE2RA = NE2RA + 1
            IREPA2(1,NE2RA) = IREPA2(1,I)
            IREPA2(2,NE2RA) = IREPA2(2,I)
         END IF
   62 CONTINUE
C
      IF ( IMPRE .GT. 2 ) THEN
         WRITE (IMPRIM,260) NBARC,NBARRE,NBANRR
      END IF
C  -------------------------------------------------------------------
C  ---              LES FACES COMMUNES ET LEUR REFERENCE          ---
C  -------------------------------------------------------------------
C     ---   CONSTRUIRE LES FACES ( 2 PREMIERS POINTS ) :
      DO 72 I=1,IAFAC1
         IA1 = IREPF1(1,I)
         NUM = IREPF1(2,I)
         CALL CLNOIA(NCOPNP,NOP51,IA1,NCGE,IAS,IAR,IAF,NPO,NOPO)
         NPFACE = NBSFE(NUM,NCGE)
         DO 71 K=1,NPFACE
            NUTRFA(K) = NOPO( NLF(K,NUM,NCGE) )
   71    CONTINUE
         CALL TRIEN1(NUTRFA,NPFACE)
         ITR1(I) = NUTRFA(1) +  NUTRFA(2) + NUTRFA(3)
   72 CONTINUE
      DO 74 I=1,IAFAC2
         IA2 = IREPF2(1,I)
         NUM = IREPF2(2,I)
         CALL CLNOIA(NCOPNP,NOP52,IA2,NCGE,IAS,IAR,IAF,NPO,NOPO)
         NPFACE = NBSFE(NUM,NCGE)
         DO 73 K=1,NPFACE
            NUTRFA(K) = NTPOC( NOPO( NLF(K,NUM,NCGE) ) )
   73    CONTINUE
         CALL TRIEN1(NUTRFA,NPFACE)
         ITR2(I) = NUTRFA(1) + NUTRFA(2) + NUTRFA(3)
   74 CONTINUE
C     ---   TRIER CES 1/2 FACES :
      IF ( IAFAC1 .GT. 1 ) THEN
         CALL TRIRE3(ITR1,IREPF1,IAFAC1)
      END IF
      IF ( IAFAC2 .GT. 1 ) THEN
         CALL TRIRE3(ITR2,IREPF2,IAFAC2)
      END IF
C
C     ---   IDENTIFIER LES FACES COMMUNES :
C
C ---- SUPPRIMER LES FACES INTERNES DU MAILLAGE 1 ---
C
      NBFARE  = 0
      NBFANR  = 0
      NBFAGE  = 0
      NFINT1  = 0
      NFINT2  = 0
      I=1
 129  CONTINUE
      MULT1 = 1
      I1 = I
      IF (I.GE.IAFAC1)GOTO 130
  131 IF(ITR1(I1).EQ.ITR1(I1+1))THEN
         MULT1 = MULT1 +1
         I1    = I1+1
         IF(I1.GE.IAFAC1)GOTO 139
         GOTO 131
      ENDIF
  139 I1 = I
      I  = I+MULT1
  135 IF(MULT1.EQ.1)      GOTO 129
      IA1 = IREPF1(1,I1)
      NUM = IREPF1(2,I1)
      CALL CLNOIA(NCOPNP,NOP51,IA1,NCGE,IAS,IAR,IAF,NPO,NOPO)
      NPFACE = NBSFE(NUM,NCGE)
      DO 133 K=1,NPFACE
        NUTRFA(K) = NOPO( NLF(K,NUM,NCGE) )
  133 CONTINUE
      CALL TRIEN1(NUTRFA,NPFACE)
      ITEST = 0
      DO 134 NF1 = 1,MULT1 - 1
      NF    = I1 + NF1
      IF(ITR1(NF).EQ.-200)GOTO 134
      IA1 = IREPF1(1,NF)
      NUM = IREPF1(2,NF)
      CALL CLNOIA(NCOPNP,NOP51,IA1,NCGE,IAS,IAR,IAF,NPO,NOPO)
      NBSOM1 = NBSFE(NUM,NCGE)
      DO 136 K=1,NBSOM1
        NBP1(K) = NOPO( NLF(K,NUM,NCGE) )
  136 CONTINUE
      CALL TRIEN1(NBP1,NPFACE)
      IF(NPFACE.NE.NBSOM1)GOTO 134
      DO 137 K=1,NPFACE
      IF(NUTRFA(K).NE.NBP1(K))GOTO 134
  137 CONTINUE
C LES DEUX FACES SONT INTERNES AU MAILLAGE 1
      IF(IMPRE.LT.0.OR.IMPRE.GT.8)
     +         WRITE (IMPRIM,503) 1,(NBP1(KK) ,KK= 1, NBSOM1)
      NFINT1 = NFINT1 + 1
      ITEST  = ITEST  + 1
      IF(ITEST.GT.1)WRITE(IMPRIM,402) 1
      ITR1(I1) = -200
      ITR1(NF) = -200
  134 CONTINUE
      I1 = I1+1
      MULT1 = MULT1 - 1
      GOTO 135
  130 CONTINUE
C
C ---- SUPPRIMER LES FACES INTERNES DU MAILLAGE 2 ---
C
      I=1
  239 CONTINUE
      MULT2 = 1
      I1 = I
      IF (I.GE.IAFAC2)GOTO 140
  141 IF(ITR2(I1).EQ.ITR2(I1+1))THEN
         MULT2 = MULT2 +1
         I1    = I1+1
         IF(I1.GE.IAFAC2)GOTO 149
         GOTO 141
      ENDIF
  149 I1 = I
      I  = I+MULT2
  145 IF(MULT2.EQ.1)GOTO 239
      IA1 = IREPF2(1,I1)
      NUM = IREPF2(2,I1)
      CALL CLNOIA(NCOPNP,NOP52,IA1,NCGE,IAS,IAR,IAF,NPO,NOPO)
      NPFACE = NBSFE(NUM,NCGE)
      DO 143 K=1,NPFACE
        NUTRFA(K) = NOPO(NLF(K,NUM,NCGE))
  143 CONTINUE
      CALL TRIEN1(NUTRFA,NPFACE)
      ITEST = 0
      DO 144 NF1 = 1,MULT2 - 1
      NF = NF1 + I1
      IF(ITR2(NF).EQ.-200)GOTO 144
      IA1 = IREPF2(1,NF)
      NUM = IREPF2(2,NF)
      CALL CLNOIA(NCOPNP,NOP52,IA1,NCGE,IAS,IAR,IAF,NPO,NOPO)
      NBSOM2 = NBSFE(NUM,NCGE)
      DO 146 K=1,NBSOM2
        NBP2(K) = NOPO(NLF(K,NUM,NCGE))
  146 CONTINUE
      CALL TRIEN1(NBP2,NPFACE)
      IF(NPFACE.NE.NBSOM2)GOTO 144
      DO 147 K=1,NPFACE
      IF(NUTRFA(K).NE.NBP2(K))GOTO 144
  147 CONTINUE
C LES DEUX FACES SONT INTERNES AU MAILLAGE 2
      IF(IMPRE.LT.0.OR.IMPRE.GT.8)
     +     WRITE (IMPRIM,503) 2,(NBP2(KK) ,KK= 1, NBSOM1)
      NFINT2 = NFINT2 + 1
      ITEST  = ITEST  + 1
      IF(ITEST.GT.1)WRITE(IMPRIM,402) 2
      ITR2(I1) = -200
      ITR2(NF) = -200
  144 CONTINUE
      I1 = I1+1
      MULT2 = MULT2 - 1
      GOTO 145
  140 CONTINUE
      IF( NFINT1.NE.0)WRITE(IMPRIM,500) NFINT1
      IF( NFINT2.NE.0)WRITE(IMPRIM,501) NFINT2
C
C RECHERCHE DES FACES COMMUNES
C
      J = 1
      I = 1
      IRF0  = 0
   94 CONTINUE
C     BOUCLE I SUR FACE 2 ET J SUR FACE 1 :
         IF ( I .GT. IAFAC2 ) GO TO 95
         NCOD2 = ITR2(I)
         IF ( J .GT. IAFAC1 ) GO TO 95
         NCOD1 = ITR1(J)
      IF(NCOD1.EQ.-200)THEN
         J = J+1
         GOTO 94
      ELSEIF(NCOD2.EQ.-200)THEN
         I = I+1
         GOTO 94
      ENDIF
      IA1 = IREPF1(1,J)
      NUM = IREPF1(2,J)
      CALL CLNOIA(NCOPNP,NOP51,IA1,NCGE,IAS,IAR,IAF,NPO,NOPO)
      NBSOM1 = NBSFE(NUM,NCGE)
      DO 110 KK = 1 ,NBSOM1
       NBP1(KK) = NOPO(NLF(KK,NUM,NCGE))
  110 CONTINUE
      IA1 = IREPF2(1,I)
      NUM = IREPF2(2,I)
      CALL CLNOIA(NCOPNP,NOP52,IA1,NCGE,IAS,IAR,IAF,NPO,NOPO)
      NBSOM2 = NBSFE(NUM,NCGE)
      DO 120 KK = 1 ,NBSOM2
       NBP2(KK) = NTPOC(NOPO(NLF(KK,NUM,NCGE)))
  120 CONTINUE
      IF ( NCOD1 .EQ. NCOD2 ) THEN
C    ---   VERIFIER QUE LA FACE EST COMMUNE   ---
C
          CALL TRIEN1(NBP1,NBSOM1)
          CALL TRIEN1(NBP2,NBSOM2)
C
C       ON COMPARE TOUS LES POINTS DE LA FACE
C
         IF (NBSOM1 .NE. NBSOM2) GOTO 111
         DO 112 KK = 1 , NBSOM1
           IF (NBP1(KK) .NE. NBP2(KK)) GOTO 111
  112    CONTINUE
C
C       ON A UNE FACE COMMUNE
C
            NBFAGE = NBFAGE + 1
            JAFAC  = J
            IREF1 = IREPF1(3,JAFAC)
            IAFAC = I
            IREF2 = IREPF2(3,IAFAC)
            IEX1M1 = NBP1(1)
            IEX2M1 = NBP1(2)
            IEX3M1 = NBP1(3)
            IEX1M2 = NTPOC1(IEX1M1)
            IEX2M2 = NTPOC1(IEX2M1)
            IEX3M2 = NTPOC1(IEX3M1)
            IF ( IREF1 .NE. IREF2 ) THEN
               IF ( IOPT .EQ. 0 ) THEN
                  IRF0 = IRF0 + 1
                  IF(IMPRE.GT.8.OR.IMPRE.LT.0)
     +            WRITE (IMPRIM,280) IEX1M1,IEX2M1,IEX3M1,IREF1,
     +                               IEX1M2,IEX2M2,IEX3M2,IREF2
C                 ---  REFERENCE FACES RECOLLEES MISE A ZERO :
                  IREPF1(3,JAFAC) = -100
                  IREPF2(3,IAFAC) = -100
                  NBFARE = NBFARE + 1
               ELSE
                  IF(IMPRE.GT.8.OR.IMPRE.LT.0)
     +            WRITE (IMPRIM,290) IEX1M1,IEX2M1,IEX3M1,IREF1,
     +                               IEX1M2,IEX2M2,IEX3M2,IREF2
                  NBFANR = NBFANR + 1
               END IF
            ELSE
               NBFARE = NBFARE + 1
            END IF
            I = I + 1
            J = J + 1
            GOTO 113
  111     CONTINUE
           MULT1 = 1
           DO 153 KN = J+1,IAFAC1
            IF(ITR1(KN).EQ.-200) GOTO 153
            IF(ITR1(KN).NE.NCOD1)GOTO 154
            MULT1 = MULT1 +1
            JMAX  = KN
  153      CONTINUE
  154      IF(MULT1.EQ.1)THEN
C --- TROU DANS LE RECOLLEMENT ---
              WRITE(IMPRIM,506) 2,IEX1M2,IEX2M2,IEX3M2
              I = I + 1
  159         IF(ITR2(I).EQ.-200)THEN
                 I = I + 1
                 GOTO 159
              ELSEIF(ITR2(I).NE.NCOD2)THEN
C --- TROU DANS LE RECOLLEMENT ---
                 WRITE(IMPRIM,506) 1,IEX1M1,IEX2M1,IEX3M1
                 J = J + 1
              ENDIF
              GOTO 94
           ENDIF
           ITEST = 0
           DO 105 KN = J+1,JMAX
            NCOD1 = ITR1(KN)
            IF(NCOD1.EQ.-200)GOTO 105
            IA1 = IREPF1(1,KN)
            NUM = IREPF1(2,KN)
            CALL CLNOIA(NCOPNP,NOP51,IA1,NCGE,IAS,IAR,IAF,NPO,NOPO)
            NBSOM1 = NBSFE(NUM,NCGE)
            DO 150 KK = 1 ,NBSOM1
            NBP1(KK) = NOPO(NLF(KK,NUM,NCGE))
  150       CONTINUE
            CALL TRIEN1(NBP1,NBSOM1)
            IF (NBSOM1 .NE. NBSOM2) GOTO 105
            DO 155 KK = 1 , NBSOM1
            IF (NBP1(KK) .NE. NBP2(KK)) GOTO 105
  155       CONTINUE
C --- FACE RECOLLEES ---
            ITR1(KN) = -200
            ITR2(I)  = -200
C            ITEST = 1
C
C       ON A UNE FACE COMMUNE
C
            NBFAGE = NBFAGE + 1
            JAFAC  = KN
            IREF1 = IREPF1(3,JAFAC)
            IAFAC = I
            IREF2 = IREPF2(3,IAFAC)
            IEX1M1 = NBP1(1)
            IEX2M1 = NBP1(2)
            IEX3M1 = NBP1(3)
            IEX1M2 = NTPOC1(IEX1M1)
            IEX2M2 = NTPOC1(IEX2M1)
            IEX3M2 = NTPOC1(IEX3M1)
            IF ( IREF1 .NE. IREF2 ) THEN
               IF ( IOPT .EQ. 0 ) THEN
                  IRF0 = IRF0 + 1
                  IF(IMPRE.GT.8.OR.IMPRE.LT.0)
     +            WRITE (IMPRIM,280) IEX1M1,IEX2M1,IEX3M1,
     +                               IEX1M2,IEX2M2,IEX3M2
C                 ---  REFERENCE FACES RECOLLEES MISE A ZERO :
                  IREPF1(3,JAFAC) = -100
                  IREPF2(3,IAFAC) = -100
                  NBFARE = NBFARE + 1
               ELSE
                  WRITE (IMPRIM,290) IEX1M1,IEX2M1,IEX3M1,
     +                               IEX1M2,IEX2M2,IEX3M2
                  NBFANR = NBFANR + 1
               END IF
            ELSE
               NBFARE = NBFARE + 1
            END IF
            GOTO 157
  105       CONTINUE
            IF(ITEST.EQ.0)WRITE(IMPRIM,506) 2,IEX1M2,IEX2M2,IEX3M2
  157       I = I + 1
  156       NCOD2 = ITR2(I)
            IF(NCOD2.EQ.-200)THEN
               I = I + 1
               GOTO 156
            ENDIF
            IF(NCOD2.NE.NCOD1)J = JMAX + 1
          GOTO 94
  113     CONTINUE
         ELSE
C        ---   FACE NON COMMUNE  ( AU MEME RANG )  ---
           IF ( NCOD2 .GT. NCOD1 ) THEN
C             ---   FACE NON COMMUNE : UN TROU DANS LE RECOLLEMENT
               IEX2M2 = NCOD1 / NCODE
               IEX1M2 = NCOD1 - IEX2M2 * NCODE
               WRITE (IMPRIM,300) (NBP1(KK) ,KK= 1, NBSOM1)
               J = J + 1
           ELSE
C             ---   FACE NON COMMUNE : UN TROU DANS LE RECOLLEMENT
               IEX2M2 = NCOD2 / NCODE
               IEX1M2 = NCOD2 - IEX2M2 * NCODE
               WRITE (IMPRIM,300) (NBP2(KK) ,KK= 1, NBSOM2)
               I = I + 1
           END IF
         END IF
      GO TO 94
   95 CONTINUE
      IF(IMPRE.GE.2.AND.IRF0.GT.0)WRITE(IMPRIM,507) IRF0
C     ---  LES FACES MODIFIEES   ---
      NE1RF = 0
      DO 96 I=1,IAFAC1
         ITEST = IREPF1(3,I)
         IF ( ITEST .EQ. -100 ) THEN
            NE1RF = NE1RF + 1
            IREPF1(1,NE1RF) = IREPF1(1,I)
            IREPF1(2,NE1RF) = IREPF1(2,I)
         END IF
   96 CONTINUE
      NE2RF = 0
      DO 97 I=1,IAFAC2
         ITEST = IREPF2(3,I)
         IF ( ITEST .EQ. -100 ) THEN
            NE2RF = NE2RF + 1
            IREPF2(1,NE2RF) = IREPF2(1,I)
            IREPF2(2,NE2RF) = IREPF2(2,I)
         END IF
   97 CONTINUE
      IF ( IMPRE .GT. 2 ) THEN
         WRITE (IMPRIM,310) NBFAGE,NBFARE,NBFANR
      END IF
C     ---  NBTROU - NB MAX COMPOSANTES CONNEXES DES NOPO = 0 EN PRINCIPE
      NBTROU = NBPOC + NBFARE - NBARRE
      IF ( IMPRE .GT. 2 )THEN
          WRITE(IMPRIM,320) NBPOC,NBARRE,NBFARE
          WRITE(IMPRIM,330) NBTROU
      ENDIF
      END
