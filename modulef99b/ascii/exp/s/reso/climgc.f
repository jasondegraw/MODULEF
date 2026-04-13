      SUBROUTINE CLIMGC(M,NIVO,VTG,NFNDL1,NINDL1,NFAMAE,NIAMAE,
     +                  NFBE,NIBE,NFBDCL,NIBDCL,NFAMAS,NIAMAS,NFBS,NIBS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :
C   -----
C   PRISE  EN COMPTE DES CONDITIONS AUX LIMITES
C   TOUS LES TABLEAUX RESIDENT SIMULTANEMENT EN MEMOIRE CENTRALE
C   STOCKAGE DES SEULS COEFFICIENTS NON NULS (S.D. AMAT)
C   2 TYPES DE CONDITION AUX LIMITES
C
C       SIMPLES :     U              =   V
C                      NOEUD , DL
C
C       EN RELATION LINEAIRE :
C
C                     SOMME  ALPHA(I) * U              = BETA
C                   I=1,..,M             NOEUD(I),DL(I)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D ENTREE:
C   --------------------
C   M     : TABLEAU DE TRAVAIL DE LM MOTS
C   NIVO  :0 =>CONDITIONS AUX LIMITES SUR A SEULEMENT
C              BLOCAGE  A(I,I) = VTG
C              BLOCAGE  A(I,J) = A(J,I) = 0.
C          #0=>CONDITIONS AUX LIMITES SUR A ET B
C              BLOCAGE  B(I) = VTG * V
C              BLOCAGE  B(J) =  B(J) - A(J,I) * V   POUR I FIXE
C              BLOCAGE  A(I,I) = VTG
C              BLOCAGE  A(I,J) = A(J,I) = 0.
C   VTG   : VALEUR DE MULTIPLICATION DES COEFFICIENTS DIAGONAUX DES D.L
C           BLOQUES
C   NF(NI)SD : FICHIER ET NIVEAU DES SD NDL1 AMAT B BDCL AMAT ET B (OUT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR: A.PERRONNET LAN189 PARIS ET IRIA    DECEMBRE  1979
C              : X.DESROCHES  LABO ANALYSE NUMERIQUE PARIS MARS 1980
C              : P.JOLY    LABO ANALYSE NUMERIQUE PARIS OCTOBRE 1980
C ......................................................................
      DIMENSION M(*)
      DIMENSION NZAMAT(22),NZB(16),NZBDCL(22)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(29),IMPRE,IFILL(3)
      COMMON/ALAMAT/NEAMAT,NAMAT0,IAMAT0,LAMAT0,NAMAT1,IAMAT1,LAMAT1,
     +                     NAMAT2,IAMAT2,LAMAT2,NAMAT3,IAMAT3,LAMAT3,
     +                     NAMAT4,IAMAT4,LAMAT4,NAMAT5,IAMAT5,LAMAT5,
     +                     NAMAT6,IAMAT6,LAMAT6
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      COMMON/ALBDCL/NEBDCL,NBCL0,IABCL0,LBCL0,
     +  NBCL1,IABCL1,LBCL1,NBCL2,IABCL2,LBCL2,NBCL3,IABCL3,LBCL3,
     +  NBCL4,IABCL4,LBCL4,NBCL5,IABCL5,LBCL5,NBCL6,IABCL6,LBCL6
      EQUIVALENCE (NZAMAT(1),NEAMAT),(NZB(1),NEB),(NZBDCL(1),NEBDCL)
C
C     IMPRESSION ET TESTS SUR LES NO DE FICHIERS
C     ------------------------------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) (NX(I),I = 1,20)
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) NIVO,VTG,NFNDL1,NINDL1,
     +NFAMAE,NIAMAE,NFBE,NIBE,NFBDCL,NIBDCL,NFAMAS,NIAMAS,NFBS,NIBS
      IF(NFAMAE.GE.0 .AND. NFAMAS.GE.0 .AND. NFBE.GE.0 .AND.
     +NFBS.GE.0) GOTO 13
         WRITE (IMPRIM,120) NFAMAE,NFAMAS,NFBE,NFBS
         STOP
C
C     INITIALISATIONS
C     ---------------
   13 NDSM   = 0
C
C     ADRESSAGE DE LA S.D.E. AMAT
C     ---------------------------
      CALL SDREST(M,'AMAT',NFAMAE,NIAMAE,NZAMAT,22,
     +            NCAMAT,ICAMAT)
      IF(NFAMAE.GT.0) READ(NFAMAE) LE,(M(IAMAT6-1+I),I = 1,LE)
C
      IF ( NIAMAE .NE. NIAMAS ) THEN
      CALL COPISD(M,'AMAT',7,NIAMAE,NCAMAT,ICAMAT,NIAMAS,NCAMAS,ICAMAS)
      CALL INICSD(M,'AMAT',NIAMAS,NZAMAT,22,NCAMAS,ICAMAS)
      M(IAMAT0 + 30) = 3
      ELSE
         M(IAMAT0+30) = M(IAMAT0+30)+1
         NCAMAS = NCAMAT
         ICAMAS = ICAMAT
      END IF
C
      NOE1    = M(IAMAT2+7)
      NCODSA  = M(IAMAT2+5)
      ND      = M(IAMAT2+6)
      NTY     = M(IAMAT2+1)
      CALL TYPMOT(NTY,NBREMO)
      IF ( M(IAMAT2+4) .NE. 1 ) THEN
         WRITE (IMPRIM,130)
         STOP
      END IF
C
C     ADRESSAGE DE LA S.D.E. B
C     ------------------------
      IF(NIVO.EQ.0) GOTO 17
      CALL SDREST(M,'B   ',NFBE,NIBE,NZB,16,NCBE,ICBE)
      IF(NFBE.GT.0) READ(NFBE) LE,(M(IAB4-1+I),I = 1,LE)
C
      IF ( NIBE .NE. NIBS ) THEN
         CALL COPISD(M,'B   ',5,NIBE,NCBE,ICBE,NIBS,NCBS,ICBS)
         CALL INICSD(M,'B   ',NIBS,NZB,16,NCBS,ICBS)
         M(IAB0 + 30) = 2
      ELSE
         M(IAB0+30) = M(IAB0+30)+1
         NCBS = NCBE
         ICBS = ICBE
      END IF
C
      NDSM  = M(IAB2+2)
      NTYB  = M(IAB2)
      NOEB  = M(IAB2+6)
      NDB   = M(IAB2+8)
      IF(NTY.EQ.NTYB .AND. NOE1.EQ.NOEB .AND. ND.EQ.NDB) GOTO 17
         WRITE (IMPRIM,150) NTY,NTYB,NOE1,NOEB,ND,NDB
         STOP
C
C     ADRESSAGE DE LA S.D.E. NDL1
C     ---------------------------
   17 NOE1 = NOE1+1
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     ADRESSAGE DE LA S.D.E. BDCL
C     ---------------------------
      CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,
     +            NCBDCL,ICBDCL)
      NCLRL = M(IABCL2+2)
      IF (NIVO .EQ. 0) NDSM = MAX(NDSM,1)
      IF(NCLRL.LE.0) GOTO 11
      NCART = M(IABCL2+1)
      NOPFI = M(IABCL2+3)
C
C    ADRESSAGE DES TABLEAUX AUXILIAIRES
C    ---------------------------------
      NMMAT5=M(IABCL2+6)
C    N:MAJORANT DU NBRE DE TERMES DE LA R.L.
      N=(NMMAT5-5*NCLRL)/2+2
      IF(NCODSA) 21,20,20
C      MATRICE SYMETRIQUE
   20 IALIG=0
      LLIG=N
      CALL READRE(1,':LIG',IALIG,LLIG,M,I)
      IAV=0
      LV=N*NBREMO
      CALL READRE(NTY,':V  ',IAV,LV,M,I)
      IAICO=0
      LICO=NTDL
      CALL READRE(1,':ICO',IAICO,LICO,M,I)
      IAVAL=0
      LVAL=NTDL*NBREMO
      CALL READRE(NTY,':VAL',IAVAL,LVAL,M,I)
      IF(NTY.EQ.5) GOTO 99
      CALL CLGC2R(M,NTDL,NCLRL,NOPFI,NCART,NFBDCL,NIVO,VTG,NCODSA,
     +M(IALIG),M(IAV),M(IAVAL),M(IAICO),M(IABCL5),M(IABCL6),IABCL6,
     +M(IAMAT4),M(IAMAT5),M(IAMAT6),NDSM,M(IAB4))
      GOTO 23
   99 CALL CLGC2D(M,NTDL,NCLRL,NOPFI,NCART,NFBDCL,NIVO,VTG,NCODSA,
     +M(IALIG),M(IAV),M(IAVAL),M(IAICO),M(IABCL5),M(IABCL6),IABCL6,
     +M(IAMAT4),M(IAMAT5),M(IAMAT6),NDSM,M(IAB4))
   23 CALL TUER(':VAL',M)
      CALL TUER(':ICO',M)
      CALL TUER(':LIG',M)
      CALL TUER(':V  ',M)
      GO TO  11
C    MATRICE NON SYMETRIQUE
   21 IALIGN=0
      LLIGN=N
      CALL READRE(1,':LIG',IALIGN,LLIGN,M,I)
      IAV=0
      LV=N*NBREMO
      CALL READRE(NTY,':V  ',IAV,LV,M,I)
      LVAL=NTDL*NBREMO
      CALL READRE(NTY,':VAL',IAVAL,LVAL,M,I)
      IF(NTY.EQ.5) GO TO  22
      CALL CLGC3R(M,NTDL,NCLRL,NOPFI,NCART,NFBDCL,NIVO,VTG,NCODSA,
     +M(IALIGN),M(IAV),M(IAVAL),M(IABCL5),M(IABCL6),IABCL6,
     +M(IAMAT4),M(IAMAT5),M(IAMAT6),NDSM,M(IAB4))
      GO TO  29
   22 CALL CLGC3D(M,NTDL,NCLRL,NOPFI,NCART,NFBDCL,NIVO,VTG,NCODSA,
     +M(IALIGN),M(IAV),M(IAVAL),M(IABCL5),M(IABCL6),IABCL6,
     +M(IAMAT4),M(IAMAT5),M(IAMAT6),NDSM,M(IAB4))
   29 CALL TUER(':LIG',M)
      CALL TUER(':V  ',M)
      CALL TUER(':VAL',M)
      GO TO  11
C
C     A MATRICE QUELCONQUE . BLOCAGE DES U(I) = ALPHA
C     -----------------------------------------------
   11 IF(NTY.EQ.5) GO TO 27
      CALL CLGC1R(M,M(IABCL2),M(IABCL3),M(IABCL4),IABCL4,NFBDCL,VTG,
     +NIVO,NTDL,NCODSA,M(IAMAT4),M(IAMAT5),M(IAMAT6),
     +NDSM,M(IAB4))
      GOTO 28
   27 CALL CLGC1D(M,M(IABCL2),M(IABCL3),M(IABCL4),IABCL4,NFBDCL,VTG,
     +NIVO,NTDL,NCODSA,M(IAMAT4),M(IAMAT5),M(IAMAT6),
     +NDSM,M(IAB4))
C
C      SAUVEGARDE DE LA S.D.S B
C     -------------------------
   28 IF(NIVO.EQ.0) GOTO 14
      CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCBS,ICBS,I)
      IF(NFBS.LE.0) GOTO 14
      LE = NBREMO * NDSM * NTDL
      WRITE(NFBS) LE,(M(IAB4-1+I),I = 1,LE)
      NEB = NEB+1
C
C     SAUVEGARDE DE LA S.D.S. AMA
C     ---------------------------
   14 CALL SDSAUV(M,'AMAT',NFAMAS,NIAMAS,NZAMAT,22,
     +            NCAMAS,ICAMAS,         I)
      IF (NFAMAS.LE.0) GOTO  15
      I = NTDL
      IF(NCODSA.NE.0) I = M(IAMAT2+2)
      LE = I * NBREMO
      WRITE(NFAMAS) LE,(M(IAMAT6-1+I),I = 1,LE)
      NEAMAT = NEAMAT + 1
   15 CONTINUE
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,140)
C
C 100 FORMAT(1X,78('&')/' MODULE CLIMGC : ',20A4)                       #GB
C 110 FORMAT(' PROCESSING OPTION             (NIVO) : ',I6,/,           #GB
C    +       ' PENALTY VALUE                  (VTG) : ',G15.7,/,        #GB
C    +       ' INPUT D.S. NDL1  (NFNDL1 AND NINDL1 ) : ',2I6,/,         #GB
C    +       ' INPUT D.S. AMAT  (NFAMAT AND NIAMAT ) : ',2I6,/,         #GB
C    +       ' INPUT D.S. B     (NFBE   AND NIBE   ) : ',2I6,/,         #GB
C    +       ' INPUT D.S. BDCL  (NFBDCL AND NIBDCL ) : ',2I6,/,         #GB
C    +       ' OUTPUT D.S. AMAT (NFAMAT AND NIAMAT ) : ',2I6,/,         #GB
C    +       ' OUTPUT D.S. B    (NFBS   AND NIBS   ) : ',2I6,/)         #GB
C 120 FORMAT(/' %% ERROR CLIMGC : NFAMAT ',I6,' NFAMATS ',I6,           #GB
C    +' NFB ',I6,' NFBS ',I6,/,                                         #GB
C    +20X,' ALL THESE VALUES MUST BE POSITIVE OR ZERO '/)               #GB
C 130 FORMAT(/' %% ERROR CLIMGC : THE NUMBER OF BLOCKS OF THE INPUT',   #GB
C    + ' D.S. AMAT MUST BE 1'/)                                         #GB
C 140 FORMAT(' END OF MODULE CLIMGC ',/,1X,78('&'))                     #GB
C 150 FORMAT(' %% ERROR CLIMGC : IN AMAT AND B THE FOLLOWING VALUES',   #GB
C    +' MUST BE EQUAL'/' TYPE ',2I6,' NOE ',2I6,' ND ',2I6/)            #GB
C
  100 FORMAT(1X,78('&')/' MODULE CLIMGC : ',20A4)                       #F
  110 FORMAT(' OPTION DE TRAITEMENT     (NIVO) : ',I6,/,                #F
     +       ' VALEUR DE PENALISATION    (VTG) : ',G15.7,/,             #F
     +       ' S.D.E. NDL1 (NFNDL1 ET NINDL1 ) : ',2I6,/,               #F
     +       ' S.D.E. AMAT (NFAMAT ET NIAMAT ) : ',2I6,/,               #F
     +       ' S.D.E. B    (NFBE   ET NIBE   ) : ',2I6,/,               #F
     +       ' S.D.E. BDCL (NFBDCL ET NIBDCL ) : ',2I6,/,               #F
     +       ' S.D.S. AMAT (NFAMAT ET NIAMAT ) : ',2I6,/,               #F
     +       ' S.D.S. B    (NFBS   ET NIBS   ) : ',2I6,/)               #F
  120 FORMAT(/' %% ERREUR CLIMGC : NFAMAT ',I6,' NFAMATS ',I6,          #F
     +' NFB ',I6,' NFBS ',I6,/,                                         #F
     +20X,' TOUTES CES VALEURS DOIVENT ETRE POSITIVES OU NULLES '/)     #F
  130 FORMAT(/' %% ERREUR CLIMGC : LE NOMBRE DE BLOC DE LA S.D.E. AMAT',#F
     +' DOIT ETRE  1'/)                                                 #F
  140 FORMAT(' FIN DU MODULE CLIMGC ',/,1X,78('&'))                     #F
  150 FORMAT(' %% ERREUR CLIMGC : DANS AMAT ET B LES VALEURS SUIVANTES',#F
     +' DOIVENT ETRE EGALES'/' TYPE ',2I6,' NOE ',2I6,' ND ',2I6/)      #F
C
      END
