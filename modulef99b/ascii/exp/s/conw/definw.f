      SUBROUTINE DEFINW(M)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ECRIRE LE PROGRAMME DE DEFINITION D'UN ELEMENT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE    INRIA 1985
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,MI(1020)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE
     +             ,IMPLEC,INILEC,FILLER
      CHARACTER*72 NOMFIC,LIGNE,OUINON*4,NOMFIS*6
      CHARACTER*4 CHAR4,NOM1,NOM2,NOM3,NOMPRO*30,SIGN(100)*16
      LOGICAL ITEST,ISORT
      DIMENSION M(*),MD(100),XD(100),XDP(100),NINC(100),NBDL(100),
     +          NUMC(100),NUMDL(100),NTYNO(100),NTYPO(100)
C
  100 FORMAT(1X,37('*'),/,' ECRITURE D''UN PROGRAMME DE DEFINITION'/1X,
     +       37('*')/)
  110 FORMAT(' -- NOM DU FICHIER A CREER ( 6 CARACTERES ) ?')
  120 FORMAT(6X,10A)
  130 FORMAT('C  ',67('+'))
  131 FORMAT('C  ',67('.'))
  132 FORMAT(10A)
  133 FORMAT(A,I6)
  140 FORMAT(' -- NOM DE L''ELEMENT ( 2 * 4 CARACTERES ) ?')
  150 FORMAT(' -- NOM DE LA CLASSE DE PROBLEME ( 4 CARACTERES ) ?')
  160 FORMAT(' -- NOM DU PROGRAMMEUR ( 1 A 30 CARACTERES ) ? ')
  170 FORMAT(' -- CODE DE L''ELEMENT DANS LA BIBLI. (2 CHIFFRES) ?')
  180 FORMAT(' -- NOMBRE D',A,' ?')
  190 FORMAT(' -- CODE GEOMETRIQUE DE L''ELEMENT ?')
  200 FORMAT(' -- DIMENSION DE L''ESPACE ?')
  205 FORMAT(' -- QUELQUES INFORMATIONS (OUI-NON) ?')
  210 FORMAT(' -- NOEUDS ET POINTS COINCIDENT (OUI-NON) ?')
  220 FORMAT(' -- MNEMO DE L''INCONNUE VARIATIONNELLE NUMERO',I6,' ?'/
     +       ' ''1234567890123456''  ( 16 CARACTERES ) ')
  221 FORMAT(' -- NOEUDS DE TYPE ',I6,' , INCONNUE VARIATIONNELLE ',I6)
  230 FORMAT(' -- NOMBRE D',A,I6,' ?')
  240 FORMAT(' -- NUMERO D',A,I6,' ?')
  250 FORMAT(' -- LES',I6,' COORDONNEES DU',A,I6,' ?')
  270 FORMAT(6X,A,I6,A)
  280 FORMAT(6X,A/5X,'&',6X,F10.7,2(',',F10.7))
  290 FORMAT(5X,'&',5X,3(',',F10.7))
  292 FORMAT(5X,'&',5X,2(',',F10.7))
  291 FORMAT(5X,'&',5X,',',F10.7)
  300 FORMAT(5X,'&',5X,'/')
  310 FORMAT(' -- TYPE DU',A,I6)
  320 FORMAT(6X,A/5X,'&',6X,I6,5(',',I6))
  330 FORMAT(5X,'&',5X,6(',',I6))
  335 FORMAT(5X,'&',5X,5(',',I6))
  334 FORMAT(5X,'&',5X,4(',',I6))
  333 FORMAT(5X,'&',5X,3(',',I6))
  332 FORMAT(5X,'&',5X,2(',',I6))
  331 FORMAT(5X,'&',5X,',',I6)
  340 FORMAT(6X,A,I6,A,I6,A,I6,A)
  350 FORMAT(6X,A,A,A,I6,A)
C
      WRITE (IMPRIM,100)
C
C  NOM DU PROGRAMME
C  ----------------
      WRITE (IMPRIM,110)
      CALL LIBCAR(NOMFIS)
      NFDATA = 37
      NOMFIC = NOMFIS//'.FORTRAN'
      CLOSE (NFDATA)
      CALL TRUNIT (NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
C  L ENTETE
C  --------
      WRITE (NFDATA,120) 'SUBROUTINE ',NOMFIS,'(M)'
      WRITE (NFDATA,130)
      WRITE (IMPRIM,140)
      CALL LIBMAJ(NOM1)
      CALL LIBMAJ(NOM2)
      WRITE (IMPRIM,150)
      CALL LIBMAJ(NOM3)
      WRITE (NFDATA,132) 'C BUT : DESCRIPTION DES CARACTERISTIQUES DE ',
     +        'L ELEMENT ',NOM1,' ',NOM2,' ',NOM3
      WRITE (NFDATA,132) 'C ---   '
      WRITE (NFDATA,132) 'C INITIALISATION DES TABLEAUX ','MD ET XDP',
     +        ' : CF. BROCHURE 95'
      WRITE (NFDATA,130)
      WRITE (IMPRIM,160)
      CALL LIBMAJ(NOMPRO)
      WRITE (NFDATA,132) 'C PROGRAMMEUR : ',NOMPRO,' , INRIA 1987'
      WRITE (NFDATA,131)
C
C     ---  LE TABLEAU MD  ---
C
      WRITE (IMPRIM,170)
      CALL LIBENT(NCODE)
      IF ( NOM3 .EQ. 'THER' ) THEN
         NCODE = 100000 + NCODE
      ELSE IF ( NOM3 .EQ. 'ELAS' ) THEN
         NCODE = 200000 + NCODE
      END IF
      WRITE (IMPRIM,190)
      CALL LIBENT(NCGE)
      WRITE (IMPRIM,180) 'E NOEUDS'
      CALL LIBENT(NNO)
      WRITE (IMPRIM,180) 'E POINTS'
      CALL LIBENT(NPO)
      NTAB = 0
      WRITE (IMPRIM,200)
      CALL LIBENT(NDIM)
   99 WRITE (IMPRIM,205)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 99
      ICAS = 0
      IF ( ITEST ) CALL DEFMEN(ICAS)
      WRITE (IMPRIM,180) '''INCONNUES VARIATIONNELLES'
      CALL LIBENT(NINCFV)
      WRITE (IMPRIM,180) 'E TYPES DE NOEUDS'
      CALL LIBENT(NONNO)
      WRITE (IMPRIM,180) 'E TYPES DE POINTS'
      CALL LIBENT(NONPO)
      NCACAR = 0
    1 WRITE (IMPRIM,210)
      NCOPNP = 1
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 1
      IF ( .NOT. ITEST ) NCOPNP = 0
      DO 2 J=1,NINCFV
         WRITE (IMPRIM,220) J
         CALL LIBMAJ(SIGN(4*(J-1)+1))
    2 CONTINUE
      DO 3 J=1,NONNO
         WRITE (IMPRIM,230) ' INCONNUE VARIATIONNELLE DU TYPE DE NOEUDS'
     +                       ,J
         CALL LIBENT(NINC(J))
    3 CONTINUE
      L = 0
      DO 5 J=1,NONNO
         WRITE (IMPRIM,133) ' NOEUDS DE TYPE',J
         DO 4 K=1,NINC(J)
            WRITE (IMPRIM,240) 'E L INCONNUE VARIATIONNELLE',K
            L = L + 1
            CALL LIBENT(NUMC(L))
            WRITE (IMPRIM,230) 'E DEGRES DE LIBERTE DE L INCONNUE VARIAT
     +IONNELLE',K
            CALL LIBENT(NBDL(L))
    4    CONTINUE
    5 CONTINUE
      KK = 0
   98 WRITE (IMPRIM,205)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 98
      ICAS = 1
      IF ( ITEST ) CALL DEFMEN(ICAS)
      K1 = 0
      DO 8 J=1,NONNO
         DO 7 K=1,NINC(J)
            WRITE (IMPRIM,221) J,K
            K1 = K1 + 1
            DO 6 L=1,NBDL(K1)
               WRITE (IMPRIM,240) 'U MNEMONIQUE DU DL ',L
               KK = KK + 1
               CALL LIBENT(NUMDL(KK))
    6       CONTINUE
    7    CONTINUE
    8 CONTINUE
C
      IF ( NONNO .EQ. 1 ) THEN
         DO 9 J=1,NNO
            NTYNO(J) = 1
    9    CONTINUE
      ELSE
         DO 10 J=1,NNO
            WRITE (IMPRIM,310) ' NOEUD',J
            CALL LIBENT(NTYNO(J))
   10    CONTINUE
      END IF
      IF ( NONPO .EQ. 1 ) THEN
         DO 11 J=1,NPO
            NTYPO(J) =  1
   11    CONTINUE
      ELSE
         DO 12 J=1,NPO
            WRITE (IMPRIM,310) ' POINT',J
            CALL LIBENT(NTYPO(J))
   12    CONTINUE
      END IF
C
C     -------  REMPLIR MD  ------
C
      DO 13 J=1,100
         MD(J) = 0
   13 CONTINUE
C
      MD(5) = NCODE
      MD(6) = NCGE
      MD(7) = NNO
      MD(8) = NPO
      MD(9) = NTAB
      MD(10) = NDIM
      MD(11) = NINCFV
      MD(12) = NONNO
      MD(13) = NONPO
      MD(14) = NCACAR
      MD(15) = NCOPNP
C
      IADR = 16
      IDEC = 15 + NINCFV * 4
      DO 14 J=1,NONNO
         MD(IDEC+J) = NINC(J)
   14 CONTINUE
      LL = IDEC + NONNO
      KK = 0
      DO 16 J=1,NONNO
         DO 15 K=1,NINC(J)
            LL = LL + 1
            KK = KK + 1
            MD(LL) = NUMC(KK)
            LL = LL + 1
            MD(LL) = NBDL(KK)
   15    CONTINUE
   16 CONTINUE
      KK = 0
      K1 = 0
      DO 19 J=1,NONNO
         DO 18 K=1,NINC(J)
            K1 = K1 + 1
            DO 17 L=1,NBDL(K1)
               KK = KK + 1
               LL = LL + 1
               MD(LL) = NUMDL(KK)
   17       CONTINUE
   18    CONTINUE
   19 CONTINUE
C
      LL = LL + 1
      CALL TRTATA(NTYNO,MD(LL),NNO)
      LL = LL + NNO
      CALL TRTATA(NTYPO,MD(LL),NPO)
      LL = LL + NPO
C
      LONG  = LL - 1
      MD(1) = LONG - 1
C
C     ------ ECRITURE DE MD  ------
C
      LONG3 = NDIM * ( NNO + NPO )
      LONG2 = LONG3 + 1
      WRITE (NFDATA,340) 'DIMENSION M(*),MD(',LONG,'),XD(',LONG2,
     +                   '),XDP(',LONG3,')'
      WRITE (NFDATA,120) 'EQUIVALENCE (XD(1),LD),(XD(2),XDP(1))'
      LONG6 = MIN (6,LONG)
      WRITE (NFDATA,320) 'DATA  MD/',(MD(J),J=1,LONG6)
      IFIN = LONG6
      LONGR = LONG
      IF ( LONG .GT. 6 ) THEN
   21    LONGR = LONGR - LONG6
         IDEB = IFIN  + 1
         IFIN = IDEB + MIN (6,LONGR) - 1
         ILONG = IFIN - IDEB + 1
         IF ( ILONG .EQ. 1 ) WRITE (NFDATA,331) (MD(J),J=IDEB,IFIN)
         IF ( ILONG .EQ. 2 ) WRITE (NFDATA,332) (MD(J),J=IDEB,IFIN)
         IF ( ILONG .EQ. 3 ) WRITE (NFDATA,333) (MD(J),J=IDEB,IFIN)
         IF ( ILONG .EQ. 4 ) WRITE (NFDATA,334) (MD(J),J=IDEB,IFIN)
         IF ( ILONG .EQ. 5 ) WRITE (NFDATA,335) (MD(J),J=IDEB,IFIN)
         IF ( ILONG .EQ. 6 ) WRITE (NFDATA,330) (MD(J),J=IDEB,IFIN)
         IF ( LONGR .GT. 6 ) GO TO 21
      END IF
      WRITE (NFDATA,300)
      KK = 1
      DO 23 J=1,NNO
         WRITE (IMPRIM,250) NDIM,' NOEUD ',J
         DO 22 K=1,NDIM
            CALL LIBRSP(XDP(KK))
            KK = KK + 1
   22    CONTINUE
   23 CONTINUE
      IF ( NCOPNP .EQ. 0 ) THEN
         DO 25 J=1,NPO
           WRITE (IMPRIM,250) NDIM,' POINT ',J
           DO 24 K=1,NDIM
              CALL LIBRSP(XDP(KK))
              KK = KK + 1
   24      CONTINUE
   25    CONTINUE
      ELSE
         CALL TRTATA(XDP(1),XDP(NDIM*NNO+1),NDIM*NPO)
      END IF
      LONG = NDIM * ( NPO + NNO )
      WRITE (NFDATA,270) 'DATA LD/',LONG,'/'
      LONG3 = MIN (3,LONG)
      WRITE (NFDATA,280) 'DATA XDP/',(XDP(J),J=1,LONG3)
      IFIN = LONG3
      LONGR = LONG
      IF ( LONG .GT. 3 ) THEN
   27    LONGR = LONGR - LONG3
         IDEB = IFIN  + 1
         IFIN = IDEB + MIN (3,LONGR) - 1
         ILONG = IFIN - IDEB + 1
         IF ( ILONG .EQ. 3 ) WRITE (NFDATA,290) (XDP(J),J=IDEB,IFIN)
         IF ( ILONG .EQ. 2 ) WRITE (NFDATA,292) (XDP(J),J=IDEB,IFIN)
         IF ( ILONG .EQ. 1 ) WRITE (NFDATA,291) (XDP(J),J=IDEB,IFIN)
         IF ( LONGR .GT. 3 ) GO TO 27
      END IF
      WRITE (NFDATA,300)
C
C     ------  REPORT DE LA SIGNIFICATION  ------
C
      DO 28 J=1,NINCFV
         WRITE (NFDATA,350) 'CALL TRCHTA(''',SIGN(4*(J-1)+1),''' , MD(',
     +                      IADR,') , 4 )'
         IADR = IADR + 4
   28 CONTINUE
C
C     ------ REPORT DES NOMS  ------
C
      WRITE (NFDATA,120) 'MD(2) = ICHAR4(''',NOM3,''')'
      WRITE (NFDATA,120) 'MD(3) = ICHAR4(''',NOM1,''')'
      WRITE (NFDATA,120) 'MD(4) = ICHAR4(''',NOM2,''')'
      WRITE (NFDATA,120) 'CALL DOMAIL(M,M,MD,XD)'
      WRITE (NFDATA,120) 'END'
      CLOSE(NFDATA)
      END
