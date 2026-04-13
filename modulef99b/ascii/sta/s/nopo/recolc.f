      SUBROUTINE RECOLC(M1,M2,EPS,NFNOP1,NINOP1,NFNOP2,NINOP2,IOPT,IEB,
     +                  NFB1,NIB1,NFB2,NIB2,NFNOPS,NINOPS,NTNOPS,
     +                  NFBS,NIBS,NTBS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RECOLLEMENT DE DEUX MAILLAGES 'NOPO' ET EVENTUELLEMENT
C  ---   DE DEUX STRUCTURES   ' B ' S' APPUYANT SUR CES MAILLAGES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M1,M2      : LE SUPER TABLEAU ( 2 SONT POSSIBLES )
C  EPS        : PRECISION RELATIVE POUR LA COMPARAISON DES SOMMETS
C  NF(NI)NOP1(2) : FICHIER ET NIVEAU DES S.D.E. NOPO
C  IOPT       : OPTION DE RECOLLEMENT DES FRONTIERES
C        0    : SANS VERIFICATION DES REFERENCES :
C             2 SOMMETS DE REFERENCES DIFFERENTES ==> RECOLLES ET REF 0
C        1    : VERIFICATION DES REFERENCES :
C             2 SOMMETS DE REFERENCES DIFFERENTES ==> NON RECOLLES
C  IEB        : 0 : 2 NOPO SEULEMENT ,  1 :  2 NOPO ET 2 B
C  NF(NI)B1(2) : FICHIER ET NIVEAU DES S.D.E. B (APPUYEES SUR LES NOPO)
C  NF(NI)NOPS(BS) : FICHIER ET NIVEAU DES S.D.S. NOPO ET B EVENTUELLE
C  NT(NOP,B)S : TABLEAUX ASSOCIES A LIRE SUR CARTES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEURS : P.LAUG P.L.GEORGE F.HECHT F.PISTRE  : RELEASE 1987
C ....................................................................
      CHARACTER*4 CHAR4,NAUX
      CHARACTER*80 KINFO,NTITRE
      DIMENSION M1(*),M2(*),NZNOPO(19),NZB(16)
      COMMON /ALNOPO/ NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                       NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                       NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      COMMON /ALB/ NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +                 NB3,IAB3,LB3,NB4,IAB4,LB4
      EQUIVALENCE (NENOPO,NZNOPO(1)),(NEB,NZB(1))
  100 FORMAT(1X,78('&'),/,' MODULE RECOLC : ',A,/,1X,78('&'))
  110 FORMAT(/' MAILLAGE NUMERO 1         ( NFNOP1 NINOP1 ) : ',2I6/
     +        ' MAILLAGE NUMERO 2         ( NFNOP2 NINOP2 ) : ',2I6/
     +        ' MAILLAGE RESULTAT         ( NFNOPS NINOPS ) : ',2I6)
  120 FORMAT(' RECOLLEMENT DES SOLUTIONS CORRESPONDANTES')
  130 FORMAT(' SOLUTION MAILLAGE NUMERO 1     ( NFB1 NIB1 ) : ',2I6/
     +       ' SOLUTION MAILLAGE NUMERO 2     ( NFB2 NIB2 ) : ',2I6/
     +       ' SOLUTION MAILLAGE RESULTAT     ( NFBS NIBS ) : ',2I6)
  140 FORMAT(' %% ERREUR RECOLC : NIVEAUX EGAUX POUR LES S.D. ',A)
  150 FORMAT(' %% ERREUR RECOLC : CAS NOEUDS ET POINTS NE ',
     +       'COINCIDANT PAS PARTOUT NON AUTORISE ' )
  900 FORMAT(1X,78('&'),/,' FIN DU MODULE RECOLC',/,1X,78('&'))
  200 FORMAT(' ** INFO RECOLC : PAS DE POINT COMMUN AUX 2 MAILLAGES')
  320 FORMAT(' %% ERREUR RECOLC : B EN ACCES DIRECT  ')
  340 FORMAT(' %% ERREUR RECOLC : DIMENSION ESPACE NON EGALE : ',2I6)
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
      NTITRE = KINFO('TITRE')
C
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,100) NTITRE
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) NFNOP1,NINOP1,NFNOP2,
     +                    NINOP2,NFNOPS,NINOPS
      IF ( IEB .EQ. 1 ) THEN
         IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,120)
         IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,130) NFB1,NIB1,NFB2,
     +                       NIB2,NFBS,NIBS
      END IF
C     -------------------------------------------------------
C     ---        RESTAURATION DES S.D.E.                  ---
C     -------------------------------------------------------
C     ---   MAILLAGE 1 :
      CALL SDREST(M1,'NOPO',NFNOP1,NINOP1,NZNOPO,19,N1,IN1)
C     ---   MAILLAGE 2 :
      IF ( NINOP2 .EQ. NINOP1 ) THEN
         WRITE (IMPRIM,140) 'NOPO 1 ET NOPO 2 '
         STOP
      END IF
      CALL SDREST(M1,'NOPO',NFNOP2,NINOP2,NZNOPO,19,N2,IN2)
C     ---   MAILLAGE 1+2 :
      IF ( NINOPS .EQ. NINOP1) THEN
         WRITE (IMPRIM,140) 'NOPO 1 ET NOPO S '
         STOP
      END IF
      IF ( NINOPS .EQ. NINOP2 ) THEN
         WRITE (IMPRIM,140) 'NOPO 2 ET NOPO S '
         STOP
      END IF
      CALL TUERSD(M2,'NOPO',NINOPS,1)
      CALL INICSD(M2,'NOPO',NINOPS,NZNOPO,19,N3,IN3)
      CALL SAUCSD(M2,'NOPO',NINOPS,NZNOPO,19,N3,IN3)
C
      IF ( IEB .EQ. 1 ) THEN
         IF ( NFBS .LT. 0 .OR. NFB1 .LT. 0  .OR. NFB2 .LT. 0 ) THEN
            WRITE(IMPRIM,320)
            STOP
         END IF
C        ---   SOLUTION 1 :
         CALL SDREST(M1,'B   ',NFB1,NIB1,NZB,16,NBS1,IB1)
         IF ( NIB1 .EQ. NIB2 ) THEN
            L11 = M1(IB1 + 6 )
            IF ( L11 .NE. 0 ) THEN
               IB11 = M1(IB1 + 5 )
               CALL READRE(1,':AUX',IAAUX,L11,M1,NRET)
               CALL TRTATA(M1(IB11),M1(IAAUX),L11)
            END IF
         END IF
C        ---   SOLUTION 2 :
         CALL SDREST(M1,'B   ',NFB2,NIB2,NZB,16,NBS2,IB2)
C        ---   SOLUTION 1+2 :
         IF ( NIBS .EQ. NIB1 ) THEN
            WRITE (IMPRIM,140) 'B 1 ET B S '
            STOP
         END IF
         IF ( NIBS .EQ. NIB2 ) THEN
            WRITE (IMPRIM,140) 'B 2 ET B S '
            STOP
         END IF
         CALL COPISD(M1,'B   ',5,NIB1,NBS1,IB1,NIBS,NBS3,IB3)
         CALL INICSD(M1,'B   ',NIBS,NZB,16,NBS3,IB3)
      END IF
C     -------------------------------------------------------
C     ---        TABLEAUX NOP0  ET B0  SI IEB             ---
C     -------------------------------------------------------
C           SAUF NTAB (32-IEME VARIABLE)
      NOM  = M2(IN3 + 1 )
      LONG = 32
      CALL READRE(1,CHAR4(NOM),IAN03,LONG,M2,NRET)
      M2(IN3 + 2 ) = IAN03
      M2(IN3 + 3 ) = LONG
      IF ( IEB .EQ. 1 ) THEN
         NOM  = M1(IB3 + 1 )
         CALL READRE(1,CHAR4(NOM),IB03,LONG,M1,NRET)
         M1(IB3 + 2 ) = IB03
         M1(IB3 + 3 ) = LONG
      ELSE
         IB03 = 1
      END IF
      CALL RECOT0(NINOPS,M2(IAN03),IEB,NIBS,M1(IB03))
C     -------------------------------------------------------
C     ---        TABLEAUX NOP1 ET B1  SI IEB              ---
C     -------------------------------------------------------
      IAN11 = MAX(1,M1(IN1 + 5 ))
      L11   = M1(IN1 + 6 )
      IAN12 = MAX(1,M1(IN2 + 5 ))
      L12   = M1(IN2 + 6 )
      NN13  = M2(IN3 + 4 )
      IF ( IEB .EQ. 1 ) THEN
         IB11 = MAX(1,M1(IB1 + 5 ))
         IF ( NIB1 .EQ. NIB2 ) IB11 = IAAUX
         L21  = M1(IB1 + 6 )
         IB12 = MAX(1,M1(IB2 + 5 ))
         L22  = M1(IB2 + 6 )
         NB13 = M1(IB3 + 4 )
      ELSE
         IB11 = 1
         IB12 = 1
      END IF
      CALL RECOT1(M1,M2,M2(IAN03),M1(IAN11),L11,M1(IAN12),L12,NN13,
     +            IAN13,LN13,NTNOPS,IEB,M1(IB03),M1(IB11),L21,M1(IB12),
     +            L22,NB13,IB13,LB13,NTBS)
      M2(IN3 + 5 ) = IAN13
      M2(IN3 + 6 ) = LN13
      IF ( IEB .EQ. 1 ) THEN
         M1(IB3 + 5 ) = IB13
         M1(IB3 + 6 ) = LB13
      END IF
C     -------------------------------------------------------
C     ---     VERIFICATION DE LA COHERENCE DES 2 NOPO     ---
C     -------------------------------------------------------
      IAN21 = M1(IN1 + 8 )
      IAN22 = M1(IN2 + 8 )
      NCOPNP = M1(IAN21+3)
      IF (NCOPNP.NE.1.OR.M1(IAN22+3).NE.1)THEN
            WRITE(IMPRIM,150)
            CALL ARRET(88)
      ENDIF
      NDIM  = M1(IAN21)
      NDIM2 = M1(IAN22)
      IF ( NDIM .NE. NDIM2 ) THEN
         WRITE (IMPRIM,340) NDIM,NDIM2
         STOP
      END IF
C     -------------------------------------------------------
C     ---       RECHERCHE DES POINTS COMMUNS              ---
C     -------------------------------------------------------
      IAN41 = M1(IN1 + 14 )
      IAN42 = M1(IN2 + 14 )
      NP2   = M1(IAN22 + 21 )
      NP1   = M1(IAN21 + 21 )
      IAN31 = M1(IN1 + 11 )
      IAN32 = M1(IN2 + 11 )
      IAN51 = M1(IN1 + 17 )
      IAN52 = M1(IN2 + 17 )
      NE1   = M1(IAN21 + 4 )
      NE2   = M1(IAN22 + 4 )
      NE1RF = 0
      NE2RF = 0
      CALL READRE(1,':RP1',IREFP1,NP1,M2,NRET)
      CALL READRE(1,':RP2',IREFP2,NP2,M2,NRET)
      CALL READRE(1,'POC2',IAPOC2,NP2,M2,NRET)
      CALL READRE(1,'POC1',IAPOC1,NP1,M2,NRET)
      IF(IOPT.NE.0)THEN
         CALL POICO1(M1,M1(IAN21),M1(IAN22),M1(IAN41),M1(IAN42),EPS,
     +               NBPOC,M2(IAPOC1),M2(IAPOC2),NE1,NE2,M2(IREFP1),
     +               M2(IREFP2),M1(IAN51),M1(IAN52))
      ELSE
         CALL POICON(M1,M1(IAN21),M1(IAN22),M1(IAN41),M1(IAN42),EPS,
     +               NBPOC,M2(IAPOC1),M2(IAPOC2))
      ENDIF
C     -------------------------------------------------------
C     ---        PAS DE POINTS COMMUNS                    ---
C     -------------------------------------------------------
      IF (NBPOC .EQ. 0) THEN
         WRITE (IMPRIM,200)
         NE1RE = 0
         NE2RE = 0
         NE1RA = 0
         NE2RA = 0
         GO TO 6
      END IF
C     -------------------------------------------------------------
C     ---   LES REFERENCES DES POINTS ET ARETES FACES COMMUNS   ---
C     -------------------------------------------------------------
C                 MISE A JOUR DE NBPOC ET DE M(IAPOC2)
      CALL MAXTAM(M2,IAMAX,LMAX)
      LMAX = LMAX - 50
      IF ( NDIM .LT. 3 ) THEN
         LONGTA = LMAX / 11
      ELSE
         LONGTA = LMAX / 17
      END IF
      CALL READRE(1,'INTE',INTE,   2*LONGTA ,M2,NRET)
      CALL READRE(1,'REP1',IREP1,  3*LONGTA ,M2,NRET)
      CALL READRE(1,'REP2',IREP2,  3*LONGTA ,M2,NRET)
      CALL READRE(1,'IELR',IELREC,   LONGTA ,M2,NRET)
      CALL READRE(1,'TRI1',ITR1,     LONGTA ,M2,NRET)
      CALL READRE(1,'TRI2',ITR2,     LONGTA ,M2,NRET)
      IF ( NDIM .EQ. 3 ) THEN
         CALL READRE(1,'REF1',IREPF1,  3*LONGTA ,M2,NRET)
         CALL READRE(1,'REF2',IREPF2,  3*LONGTA ,M2,NRET)
      END IF
      IF ( NDIM .EQ. 2 ) THEN
         CALL REFCO2(NE1,NP1,M2(IAPOC1),M2(IAPOC2),NE2,NP2,NBPOC,
     +            M1(IAN51),M1(IAN52),IOPT,M2(IREFP1),M2(IREFP2),
     +            M2(IREP1),M2(IREP2),M2(ITR1),M2(ITR2),M2(IELREC),
     +            NE1RE,NE2RE,NE1RA,NE2RA,LONGTA)
      ELSE
         CALL REFCO3(NE1,NP1,M2(IAPOC1),M2(IAPOC2),NE2,NP2,NBPOC,
     +            M1(IAN51),M1(IAN52),IOPT,M2(IREFP1),M2(IREFP2),
     +            M2(IREP1),M2(IREP2),M2(IREPF1),M2(IREPF2),M2(ITR1),
     +            M2(ITR2),M2(IELREC),NE1RE,NE2RE,NE1RA,NE2RA,NE1RF,
     +            NE2RF,LONGTA)
      END IF
      CALL TUER(':RP2',M2)
      CALL TUER('TRI1',M2)
      CALL TUER('TRI2',M2)
      CALL TUER('INTE',M2)
      IF ( NE1RA .NE. 0 ) THEN
         CALL READRE(1,'INTE',INTE,2*NE1RA,M2,NRET)
         DO 1 J=1,NE1RA
            M2(INTE + 2 * (J-1) )     = M2( IREP1 + 3 * (J-1) )
            M2(INTE + 2 * (J-1) + 1 ) = M2( IREP1 + 3 * (J-1) + 1 )
    1    CONTINUE
         CALL TUER('REP1',M2)
         CALL RENOMM('INTE','REP1',INTE,2*NE1RA,M2)
         IREP1 = INTE
      ELSE
         IREP1 = 1
         CALL TUER('REP1',M2)
      END IF
      IF ( NE2RA .NE. 0 ) THEN
         CALL READRE(1,'INTE',INTE,2*NE2RA,M2,NRET)
         DO 2 J=1,NE2RA
            M2(INTE + 2 * (J-1) )     = M2( IREP2 + 3 * (J-1) )
            M2(INTE + 2 * (J-1) + 1 ) = M2( IREP2 + 3 * (J-1) + 1 )
    2    CONTINUE
         CALL TUER('REP2',M2)
         CALL RENOMM('INTE','REP2',INTE,2*NE2RA,M2)
         IREP2 = INTE
      ELSE
         CALL TUER('REP2',M2)
         IREP2 = 1
      END IF
      IF ( NE1RF .NE. 0 ) THEN
         CALL READRE(1,'INTE',INTE,2*NE1RF,M2,NRET)
         DO 4 J=1,NE1RF
            M2(INTE + 2 * (J-1) )     = M2( IREPF1 + 3 * (J-1) )
            M2(INTE + 2 * (J-1) + 1 ) = M2( IREPF1 + 3 * (J-1) + 1 )
    4    CONTINUE
         CALL TUER('REF1',M2)
         CALL RENOMM('INTE','REF1',INTE,2*NE1RF,M2)
         IREPF1 = INTE
      ELSE
         IREPF1 = 1
         CALL TUER('REF1',M2)
      END IF
      IF ( NE2RF .NE. 0 ) THEN
         CALL READRE(1,'INTE',INTE,2*NE2RF,M2,NRET)
         DO 5 J=1,NE2RF
            M2(INTE + 2 * (J-1) )     = M2( IREPF2 + 3 * (J-1) )
            M2(INTE + 2 * (J-1) + 1 ) = M2( IREPF2 + 3 * (J-1) + 1 )
    5    CONTINUE
         CALL TUER('REF2',M2)
         CALL RENOMM('INTE','REF2',INTE,2*NE2RF,M2)
         IREPF2 = INTE
      ELSE
         IREPF2 = 1
         CALL TUER('REF2',M2)
      END IF
      CALL READRE(1,'INTE',INTE2,NE1RE+NE2RE,M2,NRET)
      DO 3 J=1,NE1RE+NE2RE
         M2(INTE2+J-1) = M2(IELREC+J-1)
    3 CONTINUE
      CALL TUER('IELR',M2)
      CALL RENOMM('INTE','IELR',INTE2,NE1RE+NE2RE,M2)
      IELREC = INTE2
C     -------------------------------------------------------
C     ---       TABLEAUX NOP2 ET B2 SI IEB                ---
C     -------------------------------------------------------
    6 CONTINUE
      NOM  = M2(IN3 + 7 )
      LONG = 27
      CALL READRE(1,CHAR4(NOM),IAN23,LONG,M2,NRET)
      M2(IN3 + 8 ) = IAN23
      M2(IN3 + 9 ) = LONG
      IF ( IEB .EQ. 1 ) THEN
         NOM  = M1(IB3 + 7 )
         CALL READRE(1,CHAR4(NOM),IB23,LONG,M1,NRET)
         M1(IB3 + 8 ) = IB23
         M1(IB3 + 9 ) = LONG
         IB21 = M1( IB1 + 8 )
         IB22 = M1( IB2 + 8 )
      ELSE
         IB21 = 1
         IB22 = 1
         IB23 = 1
      END IF
      CALL RECOT2(M1(IAN21),M1(IAN22),M2(IAN23),NBPOC,
     +            IEB,M1(IB21),M1(IB22),M1(IB23))
C     -------------------------------------------------------
C     ---        TABLEAUX NOP3 ET B3 SI IEB               ---
C     -------------------------------------------------------
      NBGEM1 = M1(IAN21 + 24 )
      NBGEM2 = M1(IAN22 + 24 )
      NOM  = M2(IN3 + 10 )
      LONG = NBGEM1 + NBGEM2
      IF ( LONG .NE. 0 ) THEN
         CALL READRE(1,CHAR4(NOM),IAN33,LONG,M2,NRET)
         M2(IN3 + 11 ) = IAN33
         M2(IN3 + 12 ) = LONG
      END IF
      IF ( IEB .EQ. 1 ) THEN
         NOM  = M1(IB3 + 10 )
         LONG = 2
C        * CAR NBLOC EST SUPPOSE EGAL A 1 *
         CALL READRE(1,CHAR4(NOM),IB33,LONG,M1,NRET)
         M1(IB3 + 11 ) = IB33
         M1(IB3 + 12 ) = LONG
         IB31 = M1(IB1 + 11 )
         IB32 = M1(IB2 + 11 )
      ELSE
         IB31 = 1
         IB32 = 1
         IB33 = 1
      END IF
      CALL RECOT3(M1(IAN31),NBGEM1,M1(IAN32),NBGEM2,M1(IN1+18),
     +            M2(IAN33),IEB,M1(IB31),M1(IB32),M1(IB33),M1(IB23))
C     ---   TABLEAUX NOP4 ET B4  SI IEB   ---
      NOM  = M2(IN3 + 13 )
      NTYCOO = M2(IAN23 + 22 )
      CALL TYPMOT(NTYCOO,NBREMO)
      LONG = NDIM * ( NP1  + NP2 - NBPOC ) * NBREMO
      CALL READRE(NTYCOO,CHAR4(NOM),IAN43,LONG,M2,NRET)
      M2(IN3 + 14 ) = IAN43
      M2(IN3 + 15 ) = LONG
      IF ( IEB .EQ. 1 ) THEN
         NOM  = M1(IB3 + 13 )
         NTYP = M1(IB23)
         CALL TYPMOT(NTYP,NBREMO)
         LONG = M1(IB23 + 3 ) * NBREMO
         CALL READRE(NTYP,CHAR4(NOM),IB43,LONG,M1,NRET)
         M1(IB3 + 14 ) = IB43
         M1(IB3 + 15 ) = LONG
C     -------------------------------------------------------
C     ---   SAUVEGARDE DE LA S.D.S. B ( TABLEAUX 0  A 3)  ---
C     -------------------------------------------------------
         CALL INICSD(M1,'B   ',NIBS,NZB,16,NBS3,IB3)
         CALL SDSAUV(M1,'B   ',NFBS,NIBS,NZB,16,NBS3,IB3,NMEB)
         IB41 = M1(IB1 + 14 )
         IB42 = M1(IB2 + 14 )
      ELSE
         IB41 = 1
         IB42 = 1
         IB43 = 1
      END IF
      CALL RECOT4(M1(IAN41),NP1,M1(IAN42),NP2,NTYCOO,NDIM,M2(IAN43),
     +            M2(IAPOC2),IEB,M1(IB21),M1(IB22),M1(IB23),
     +            M1(IB41),M1(IB41),
     +            M1(IB42),M1(IB42),M1(IB43),M1(IB43),NFB1,NFB2,NFBS)
C     -------------------------------------------------------
C     ---            TABLEAUX NOP5                        ---
C     -------------------------------------------------------
      NOM = M2(IN3 + 16 )
      LONG = M2(IAN23 + 25 )
      CALL READRE(1,CHAR4(NOM),IAN53,LONG,M2,NRET)
      M2(IN3 + 17 ) = IAN53
      M2(IN3 + 18 ) = LONG
      NE1 = M1(IAN21 + 4 )
      NE2 = M1(IAN22 + 4 )
      LONG51 = M1(IAN21 + 25 )
      IF ( NDIM .EQ. 2 ) THEN
         CALL REC2T5(M1(IAN51),LONG51,NP1,NE1RE,M2(IELREC),NE1RA,
     +            M2(IREP1),M1(IAN52),NE2,NP2,NE2RE,NE2RA,M2(IREP2),
     +            M2(IAN53),NBPOC,M2(IAPOC2),M2(IAPOC1),M2(IREFP1))
      ELSE
         CALL REC3T5(M1(IAN51),LONG51,NP1,NE1RE,M2(IELREC),NE1RA,
     +            M2(IREP1),NE1RF,M2(IREPF1),M1(IAN52),NE2,NP2,NE2RE,
     +            NE2RA,M2(IREP2),NE2RF,M2(IREPF2),M2(IAN53),NBPOC,
     +            M2(IAPOC2),M2(IAPOC1),M2(IREFP1))
      END IF
      CALL TUER(':RP1',M2)
      CALL TUER('POC2',M2)
      CALL TUER('POC1',M2)
      IF ( NE1RF .NE. 0 ) CALL TUER('REF1',M2)
      IF ( NE2RF .NE. 0 ) CALL TUER('REF2',M2)
C     ---   CALCUL DE LPGDN   ---
      M2(IAN23+23) = LPGDN(M2(IAN53),NE1+NE2,1)
C     ---   SAUVEGARDE DE LA S.D.S. NOPO   ---
      CALL INICSD(M2,'NOPO',NINOPS,NZNOPO,19,N3,IN3)
      CALL SDSAUV(M2,'NOPO',NFNOPS,NINOPS,NZNOPO,19,N3,IN3,
     +            NMENOP)
      IF (IMPRE .GT. 0) WRITE (IMPRIM,900)
      END
