      SUBROUTINE REFCO2(NE1,NP1,NTPOC1,NTPOC,NE2,NP2,NBPOC,NOP51,
     +           NOP52,IOPT,NREFP1,NREFP2,IREPA1,IREPA2,ITR1,ITR2,
     +           IREPP,NE1RP,NE2RP,NE1RA,NE2RA,LONGTA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : LE PROBLEME DES REFERENCES DES ITEMS COMMUNS
C  ---   CAS 2D
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION NTPOC(*),NTPOC1(*),NOP51(*),NOP52(*),IFARET(2,12,2:9),
     +          NREFP1(*),NREFP2(*),IREPP(*),IREPA1(3,LONGTA),
     +          IREPA2(3,LONGTA),ITR1(LONGTA),ITR2(LONGTA)
      DIMENSION NOPO(20),INDIC(100)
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
  100 FORMAT('   P1 : ',I6,' ET P2 : ',I6,' RECOLLES , ',
     +       'REFERENCE MISE A ZERO ')
  110 FORMAT('   P1 : ',I6,' ET P2 : ',I6,' NON RECOLLES , ',
     +       'REFERENCE DIFFERENTE')
  120 FORMAT('   A1 : ',I6,' - ',I6,' REF(',I6,') ET A2 : ',I6,' - ',I6,
     +       ' REF(',I6,')  RECOLLEES , REFERENCE MISE A ZERO ')
  130 FORMAT('   A1 : ',I6,' - ',I6,' REF(',I6,') ET A2 : ',I6,' - ',I6,
     +       ' REF(',I6,')   NON RECOLLEES , REFERENCES DIFFERENTES ')
  150 FORMAT(/' NOMBRE DE SOMMETS CONFONDUS GEOMETRIQUEMENT   : ',I6/
     +       ' NOMBRE DE SOMMETS CONFONDUS EFFECTIVEMENT     : ',I6/
     +       ' NOMBRE DE SOMMETS CONFONDUS REJETTES          : ',I6/)
  160 FORMAT(/' NOMBRE D''ARETES CONFONDUES GEOMETRIQUEMENT    : ',I6/
     +       ' NOMBRE D''ARETES CONFONDUES EFFECTIVEMENT      : ',I6/
     +       ' NOMBRE D''ARETES CONFONDUES REJETTEES          : ',I6/)
  170 FORMAT(/' RESULTATS DU RECOLLEMENT : '/
     +        ' NOMBRE DE POINTS RECONNUS IDENTIQUES     : ',I6/
     +        ' NOMBRE D''ARETES RECONNUES IDENTIQUES     : ',I6/
     +        ' NOMBRE DE TROUS DUS AU RECOLLEMENT       : ',I6/)
  200 FORMAT(' %% ERREUR REFCO2 : TAILLE DE M INSUFFISANTE ')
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
      NCODE = MAX(NP1,NP2) + 1
      IARET = 0
      DO 4 I=1,NE1RP
         IAIN = IREPP(I)
         IA = IAIN
         CALL CLNOIA(NCOPNP,NOP51,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
         NARET = NBARET(NCGE)
C        ---   REFERENCE DES POINTS :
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
               INDIC(J) = 1
               KFLAG = KFLAG + 1
            ELSE
               INDIC(J) = 0
            END IF
    1    CONTINUE
C        ---   CHERCHER LES ARETES COMMUNES :
         IF ( KFLAG .LE. 1 ) GO TO 4
         DO 2 J=1,NARET
            NS1 = IFARET(1,J,NCGE)
            NS2 = IFARET(2,J,NCGE)
            IF ( INDIC(NS1)* INDIC(NS2) .EQ. 1  ) THEN
               IARET = IARET + 1
               IF ( IARET .GT. LONGTA ) THEN
                  WRITE (IMPRIM,200)
                  STOP
               END IF
               NS1 = NOPO(NS1)
               NS2 = NOPO(NS2)
               IF ( IAR .EQ. 0 ) THEN
                  NREFS = 0
               ELSE
                  NREFS = NOP51(IAR+J-1)
               END IF
               IREPA1(1,IARET) = IAIN
               IREPA1(2,IARET) = J
               IREPA1(3,IARET) = NREFS
               ITR1(IARET) = MIN(NS1,NS2) + NCODE * MAX(NS1,NS2)
            END IF
    2    CONTINUE
    4 CONTINUE
      IARET1 = IARET
C
C      ---   MAILLAGE 2 :
C      STOCKER REFERENCES POINTS RECOLLABLES ET ARETES RECOLLABLES
C      -----------------------------------------------------------
      DO 10 J=1,NP2
         NREFP2(J) = 0
   10 CONTINUE
      IMOD  = 0
      IARET = 0
      DO 14 I=1,NE2RP
         IAIN = IREPP(I+NE1RP)
         IA = IAIN
         CALL CLNOIA(NCOPNP,NOP52,IA,NCGE,IAS,IAR,IAF,NPO,NOPO)
         NARET = NBARET(NCGE)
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
               IREF1 = ABS(NREFP1(IN1))
               IREF2 = ABS(NREFS)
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
         IF ( KFLAG .LE. 1 ) GO TO 13
         DO 12 J=1,NARET
            NS1 = IFARET(1,J,NCGE)
            NS2 = IFARET(2,J,NCGE)
            IF ( INDIC(NS1)* INDIC(NS2) .EQ. 1  ) THEN
               IARET = IARET + 1
               IF ( IARET .GT. LONGTA ) THEN
                  WRITE (IMPRIM,200)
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
   13    CONTINUE
         IF ( KFLAG .EQ. 0 ) THEN
C           ---   ELEMENT NON MODIFIABLE   ---
            IMOD = IMOD + 1
            IREPP(I+NE1RP) = 0
         END IF
   14 CONTINUE
      IARET2 = IARET
C  -------------------------------------------------------------------
C      COMPRESSION DE IREPP ( MAILLAGE 2 )
C  -------------------------------------------------------------------
      IF ( IMOD .NE. 0 ) THEN
         LONG = 0
         DO 15 I=1,NE2RP
            JJ = I + NE1RP
            IF ( IREPP(JJ) .NE. 0 ) THEN
               LONG = LONG + 1
               IREPP(NE1RP + LONG ) = IREPP(JJ)
            END IF
   15    CONTINUE
         NE2RP = LONG
      END IF
C  -------------------------------------------------------------------
C      LES POINTS COMMUNS ( IMPRESSION )
C  -------------------------------------------------------------------
C      NBPORE = 0      OPTIM
      NBPONR = 0
      DO 21 I2=1,NP2
         I1 = NREFP2(I2)
         IF ( I1 .EQ. 0 ) THEN
C            --- POINT NON COMMUN   ---
             GO TO 21
         ELSE IF ( I1  .LT. 0 ) THEN
C            --- POINT COMMUN RESTANT COMMUN , REF MISE A 0   ---
C             NBPORE = NBPORE + 1
             IF ( IMPRE .GE. 5 ) WRITE (IMPRIM,100) ABS(I1),I2
         ELSE
C            --- POINT COMMUN DEVENANT NON COMMUN CAR REF     ---
             NBPONR = NBPONR + 1
             IF ( IMPRE .GE. 5 ) WRITE (IMPRIM,110) I1,I2
         END IF
   21 CONTINUE
      IF ( IMPRE .GT. 2 ) THEN
         WRITE (IMPRIM,150) NBPOC,NBPOC-NBPONR,NBPONR
      END IF
      NBPOC = NBPOC - NBPONR
C  -------------------------------------------------------------------
C  ---              LES ARETES COMMUNES ET LEUR REFERENCE          ---
C  -------------------------------------------------------------------
C     ---    TRIER ITR1 ET ELIMINER LES DOUBLES DE IREPA1   ---
C     ( DANS CE CAS ( 2D ) L'ARETE EST INTERNE )
      IF ( IARET1 .GT. 1 ) THEN
         CALL TRIRE3(ITR1,IREPA1,IARET1)
         IDEC = 0
         DO 30 J=1,IARET1-1
            NCO1 = ITR1(J+IDEC)
            NCO2 = ITR1(J+1)
            IF ( NCO1 .EQ. NCO2 ) THEN
               IDEC = IDEC - 1
               ITR1(J+1) = 0
            ELSE
               IDEC = 0
            END IF
   30    CONTINUE
         IARET = 0
         DO 31 J=1,IARET1
            IF ( ITR1(J) .NE. 0 ) THEN
               IARET = IARET + 1
               ITR1(IARET) = ITR1(J)
               IREPA1(1,IARET) = IREPA1(1,J)
               IREPA1(2,IARET) = IREPA1(2,J)
               IREPA1(3,IARET) = IREPA1(3,J)
            END IF
   31    CONTINUE
         IARET1 = IARET
      END IF
C     ---   TRIER ITR2 ET ELIMINER LES DOUBLES DE ITR2   ---
      IF ( IARET2 .GT. 1 ) THEN
         CALL TRIRE3(ITR2,IREPA2,IARET2)
         IDEC = 0
         DO 34 J=1,IARET2-1
            NCO1 = ITR2(J+IDEC)
            NCO2 = ITR2(J+1)
            IF ( NCO1 .EQ. NCO2 ) THEN
               ITR2(J+1) = 0
               IDEC = IDEC - 1
            ELSE
               IDEC = 0
            END IF
   34    CONTINUE
         IARET = 0
         DO 35 J=1,IARET2
            IF ( ITR2(J) .NE. 0 ) THEN
               IARET = IARET + 1
               ITR2(IARET) = ITR2(J)
               IREPA2(1,IARET) = IREPA2(1,J)
               IREPA2(2,IARET) = IREPA2(2,J)
               IREPA2(3,IARET) = IREPA2(3,J)
            END IF
   35    CONTINUE
         IARET2 = IARET
      END IF
C
C      ---   IDENTIFICATION DES ARETES   ---
C
      NBARRE  = 0
      NBANRR  = 0
      NBARC   = 0
      J = 1
      I = 1
   40 CONTINUE
C     BOUCLE I SUR ARETE 2 ET J SUR ARETE 1 :
      IF ( I .GT. IARET2 ) GO TO 41
         NCOD2 = ITR2(I)
         IF ( J .GT. IARET1 ) GO TO 41
         NCOD1 = ITR1(J)
         IF ( NCOD1 .EQ. NCOD2 ) THEN
C        ---   ARETE COMMUNE   ---
            NBARC = NBARC + 1
            JARET = J
            IREF1 = IREPA1(3,JARET)
            IARET = I
            IREF2 = IREPA2(3,IARET)
            IEX2M1 = NCOD1 / NCODE
            IEX1M1 = NCOD1 - IEX2M1 * NCODE
            IEX2M2 = NTPOC1(IEX2M1)
            IEX1M2 = NTPOC1(IEX1M1)
            IF ( IREF1 .NE. IREF2 ) THEN
               IF ( IOPT .EQ. 0 ) THEN
                  WRITE (IMPRIM,120) IEX1M1,IEX2M1,IREF1,IEX1M2,
     +                                IEX2M2,IREF2
C                 ---  REFERENCE ARETES RECOLLEES MISE A ZERO :
                  IREPA1(3,JARET) = -100
                  IREPA2(3,IARET) = -100
                  NBARRE = NBARRE + 1
               ELSE
                  WRITE (IMPRIM,130) IEX1M1,IEX2M1,IREF1,IEX1M2,
     +                                IEX2M2,IREF2
                  NBANRR = NBANRR + 1
               END IF
            ELSE
               NBARRE = NBARRE + 1
            END IF
            I = I + 1
            J = J + 1
         ELSE IF ( NCOD2 .GT. NCOD1 ) THEN
C        ---   ARETE NON COMMUNE  ( AU MEME RANG )  ---
            J = J + 1
         ELSE
C        ---   ARETE NON COMMUNE  ( AU MEME RANG )  ---
            I = I + 1
         END IF
      GO TO 40
   41 CONTINUE
C     ---  LES ARETES MODIFIEES   ---
      NE1RA = 0
      DO 42 I=1,IARET1
         ITEST = IREPA1(3,I)
         IF ( ITEST .EQ. -100 ) THEN
            NE1RA = NE1RA + 1
            IREPA1(1,NE1RA) = IREPA1(1,I)
            IREPA1(2,NE1RA) = IREPA1(2,I)
         END IF
   42 CONTINUE
      NE2RA = 0
      DO 43 I=1,IARET2
         ITEST = IREPA2(3,I)
         IF ( ITEST .EQ. -100 ) THEN
            NE2RA = NE2RA + 1
            IREPA2(1,NE2RA) = IREPA2(1,I)
            IREPA2(2,NE2RA) = IREPA2(2,I)
         END IF
   43 CONTINUE
C
      IF ( IMPRE .GT. 2 ) THEN
         WRITE (IMPRIM,160) NBARC,NBARRE,NBANRR
      END IF
C     ---   CONTROLE FINAL : NBTROU VOUS EST CONNU EN PRINCIPE   ---
C     - AINSI UN CONTROLE EST POSSIBLE SUR LA QUALITE DU RECOLLEMENT
      NBTROU = NBPOC - NBARRE - 1
      IF ( IMPRE .GT. 2 ) WRITE(IMPRIM,170) NBPOC,NBARRE,NBTROU
      END
