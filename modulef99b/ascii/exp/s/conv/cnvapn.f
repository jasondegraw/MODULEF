      SUBROUTINE CNVAPN(M,NOMFIC)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE APNOPO
C  ---
C  PARAMETRE D'ENTREE :  M         : SUPER-TABLEAU
C  ------------------
C  PARAMETRE DE SORTIE :  NOMFIC   : NOM DU FICHIER DE DONNEES
C  -------------------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : J-M FOUET P-L GEORGE     INRIA 84 - INRIA 1987 -
C  ....................................................................
      CHARACTER*68 TEXTE,NOMCOU*4,LIGNE*72,OUINON*4
      CHARACTER*30 IMESS
      CHARACTER*(*) NOMFIC
      LOGICAL ITEST,ISORT,ICONT,DETAIL,IPOIN,ILIGN,ISAUV
      DIMENSION IBUF(18),M(*)
      COMMON /TRAVA1/ NTITRE(20),NETC(13)
C     ---   INITIALISATION  ET INDICATEUR DE PASSAGE   ---
      IMPRIM = IINFO('IMPRIMANTE')
      ILANG  = IINFO('LANGUE')
      IPOIN = .FALSE.
      NPOINT = 0
      ILIGN = .FALSE.
      NBLIGN = 0
      ISAUV = .FALSE.
      ICONT = .TRUE.
      WRITE (IMPRIM,5000)
C     ---   NOM ET FONCTIONS INTERPRETEES OU FUNCTION FFRONT   ---
  300 CONTINUE
      WRITE (IMPRIM,1002)
      CALL LIBCAR(NOMFIC)
      NFDATA = 37
      CALL TRUNIT (NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
      CALL SAVDAT(NFDATA,NOMFIC)
      WRITE(NFDATA, 5005) ( NTITRE(J),J=1,17)
      IF (ILANG .EQ. 1) THEN
         IMESS=' --  HELP                    '
      ELSE
         IMESS=' --  DES DETAILS             '
      END IF
      CALL REPONT(ILANG,ITEST,IMESS)
      IF ( ITEST ) CALL CNVMA2
  301 CONTINUE
      WRITE (IMPRIM,5825)
      CALL LIBMAJ(OUINON)
      IF ( OUINON(1:1) .EQ. '?' ) THEN
         WRITE (IMPRIM,5827)
         GO TO 301
      ELSE
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 301
      END IF
      IF ( .NOT. ITEST ) GO TO 303
      IF (ILANG .EQ. 1) THEN
         IMESS=' --  HELP                    '
      ELSE
         IMESS=' --  DES DETAILS             '
      END IF
      CALL REPONT(ILANG,DETAIL,IMESS)
      WRITE (NFDATA,1103)
      CALL FUNCIN(DETAIL,NFDATA)
      GO TO 3000
  303 WRITE (IMPRIM,5820)
C     -------------------   LECTURE D'UN MOT CLEF    -------------------
 3000 IBACK = 0
      WRITE (IMPRIM,1003)
      CALL LIBMAJ(TEXTE)
      DETAIL = .FALSE.
      IF ( TEXTE(1:3) .EQ. 'FIN' .OR. TEXTE(1:4) .EQ. 'CONT' .OR.
     +     TEXTE(1:1) .EQ. 'F' .OR. TEXTE(1:3) .EQ. 'END' ) GO TO 3003
      IF (ILANG .EQ. 1) THEN
         IMESS=' --  HELP                    '
      ELSE
         IMESS=' --  DES DETAILS             '
      END IF
      CALL REPONT(ILANG,DETAIL,IMESS)
 3003 CONTINUE
      IBACK = IBACK + 1
      WRITE(NFDATA,5006) TEXTE
C     ------------------------   AIGUILLAGE   --------------------------
      IF ( TEXTE(1:4)                                 .EQ. 'COUR' ) THEN
         CALL FUNCIN(DETAIL,NFDATA)
      ELSE IF ( TEXTE(1:4)                            .EQ. 'POIN' ) THEN
         CALL CNVAPP(M,M,NFDATA,DETAIL,NPOINT,ICONT,IBACK)
         IF ( IBACK .NE. 0 ) GO TO 3006
         IPOIN = .TRUE.
      ELSE IF ( TEXTE(1:4)                            .EQ. 'LIGN' ) THEN
         IF ( .NOT. ICONT ) GO TO 121
         IF ( IPOIN ) GO TO 121
         BACKSPACE NFDATA
         WRITE (IMPRIM,1101)
         GO TO 3000
  121    CONTINUE
         CALL CNVAPL(M,M,NFDATA,DETAIL,NPOINT,NBLIGN,ICONT,IBACK)
         IF ( IBACK .NE. 0 ) GO TO 3006
         ILIGN = .TRUE.
      ELSE IF ( TEXTE(1:4) .EQ. 'TRIC' .OR. TEXTE(1:4) .EQ. 'QUAC') THEN
         IF ( .NOT. ICONT ) GO TO 135
         IF ( IPOIN ) GO TO 133
         WRITE (IMPRIM,1101)
  132    BACKSPACE NFDATA
         GO TO 3000
  133    IF( ILIGN ) GO TO 135
         WRITE (IMPRIM,1102)
         GO TO 132
  135    IF ( DETAIL ) THEN
            WRITE (IMPRIM,6000)
            WRITE (IMPRIM,6002)
            WRITE (IMPRIM,5160)
         END IF
         WRITE (IMPRIM,1004)
         CALL LECTU5(1,IMPRE,NIVEAU,NUDSD,NBRELI,NS1L)
         IF ( NUDSD .LE. 0 ) THEN
            WRITE (IMPRIM,5166)
            CALL LIBENT(NUDSD)
         END IF
         IBACK = IBACK + 1
         WRITE (NFDATA,1201) IMPRE,NIVEAU,NUDSD,NBRELI,NS1L
         IF ( DETAIL ) WRITE (IMPRIM,5175)
         WRITE(NFDATA, 5184)
         IBACK = IBACK + 1
         IRELI = 0
         DO 136 J1 = 1,NBRELI
            WRITE (IMPRIM,1202) J1
            IRELI = IRELI + 1
            CALL LIBENT(IBUF(IRELI))
            IF ( IRELI .EQ. 10  .OR. J1 .EQ. NBRELI ) THEN
               WRITE(NFDATA, 5185) (IBUF(J),J=1,IRELI)
               IBACK = IBACK + 1
               IRELI = 0
            END IF
  136    CONTINUE
         IF ( TEXTE(1:4) .EQ. 'QUAC' ) THEN
            IF ( DETAIL ) WRITE (IMPRIM,5190)
            WRITE (IMPRIM,1005)
            CALL LECTU2(1,IMAX,NQUAD)
            IBACK = IBACK + 1
            WRITE(NFDATA,1203) IMAX,NQUAD
            GO TO 3005
         ELSE
            IF ( DETAIL ) WRITE (IMPRIM,5191)
            WRITE (IMPRIM,1006)
            CALL LIBENT(IMAX)
            IBACK = IBACK + 1
            WRITE(NFDATA,1204) IMAX
            GO TO 3005
         END IF
      ELSE IF ( TEXTE(1:4)                              .EQ. 'TRIA' .OR.
     +          TEXTE(1:4)                              .EQ. 'TRIH' .OR.
     +          TEXTE(1:4)                            .EQ. 'BARR' ) THEN
         IF ( .NOT. ICONT ) GO TO 141
         IF ( .NOT. IPOIN ) THEN
           WRITE (IMPRIM,1101)
           BACKSPACE NFDATA
           GO TO 3000
         ENDIF
         IF ( .NOT. ILIGN ) THEN
            IF ( TEXTE(1:3) .NE. 'TRI' ) THEN
              WRITE (IMPRIM,1102)
              BACKSPACE NFDATA
              GO TO 3000
            ENDIF
         END IF
  141    IF ( DETAIL ) THEN
            WRITE (IMPRIM,6000)
            WRITE (IMPRIM,6002)
            IF ( TEXTE(1:3).NE.'TRI') THEN
               WRITE (IMPRIM,5160)
            ELSE
               WRITE (IMPRIM,5161)
            END IF
         END IF
         IF ( TEXTE(1:3) .NE. 'TRI' ) THEN
            WRITE (IMPRIM,1007)
         ELSE
            WRITE (IMPRIM,1107)
         END IF
         CALL LECTU5(1,IMPRE,NIVEAU,NUDSD,NBRELI,NS1L)
         IF ( NUDSD .LE. 0 ) THEN
            WRITE (IMPRIM,5166)
            CALL LIBENT(NUDSD)
         END IF
         IBACK = IBACK + 1
         IF ( TEXTE(1:3) .NE. 'TRI' ) THEN
         WRITE (NFDATA,1205)  IMPRE,NIVEAU,NUDSD,NBRELI,NS1L
         ELSE
         WRITE (NFDATA,1305)  IMPRE,NIVEAU,NUDSD,NBRELI,NS1L
         END IF
         IALICO = 0
         IF ( NBRELI .NE. 0 ) THEN
            CALL READRE(1,':LCO',IALICO,NBRELI,M,IRET)
            IF ( DETAIL ) WRITE (IMPRIM,5175)
            WRITE(NFDATA, 5184)
            IBACK = IBACK + 1
            IRELI = 0
            DO 142 J1 = 1,NBRELI
               WRITE (IMPRIM,1202) J1
               IRELI = IRELI + 1
               CALL LIBENT(IBUF(IRELI))
               M( IALICO+J1-1 ) = IBUF(IRELI)
               IF ( IRELI .EQ. 10  .OR. J1 .EQ. NBRELI ) THEN
                  WRITE(NFDATA, 5185) (IBUF(J),J=1,IRELI)
                  IBACK = IBACK + 1
                  IRELI = 0
               END IF
  142       CONTINUE
         END IF
         IF ( TEXTE(1:3)                              .EQ. 'TRI' ) THEN
            CALL CNVAPH(M,M,NFDATA,DETAIL,NPOINT,NBRELI,M(IALICO),NS1L,
     +                  ICONT,IBACK,TEXTE(4:4))
         END IF
         CALL TUER(':LCO',M)
         GO TO 3005
      ELSE IF ( TEXTE(1:4)                            .EQ. 'MANU' ) THEN
         IF ( ICONT ) THEN
            IF ( .NOT. IPOIN ) THEN
              WRITE (IMPRIM,1101)
              BACKSPACE NFDATA
              GO TO 3000
            ENDIF
         END IF
         CALL CNVAPC(M,M,NFDATA,DETAIL,NPOINT,ICONT,IBACK)
         IF ( IBACK .NE. 0 ) GO TO 3006
      ELSE IF ( TEXTE(1:4)                            .EQ. 'OBJE' ) THEN
         IF ( DETAIL ) THEN
            WRITE (IMPRIM,6000)
            WRITE (IMPRIM,6002)
            WRITE (IMPRIM,5246)
         END IF
         WRITE (IMPRIM,1008)
         CALL LECTU4(1,IMPRE,NIVEAU,NCGE,IREF)
         IBACK = IBACK + 1
         WRITE (NFDATA,1206) IMPRE,NIVEAU,NCGE,IREF
         GO TO 3005
      ELSE IF ( TEXTE(1:4)       .EQ. 'TRAN' .OR. TEXTE(1:4) .EQ. 'ROTA'
     +    .OR.  TEXTE(1:4)       .EQ. 'SYMD' .OR. TEXTE(1:4) .EQ. 'DILA'
     + .OR.  TEXTE(1:4)   .EQ. 'RECO' .OR. TEXTE(1:4) .EQ. 'NUME' ) THEN
C     ------   MOT CLEF 'TRAN'  'ROTA'  'SYMD'  'DILA'  'RECO'  'NUME'
         NDIM = 2
         CALL CNVAPG(M,M,NFDATA,DETAIL,TEXTE(1:4),NDIM,ICONT,IBACK)
         GO TO 3005
      ELSE IF ( TEXTE(1:3)                             .EQ. 'Q4T' ) THEN
         IF ( DETAIL ) THEN
            WRITE (IMPRIM,6000)
            WRITE (IMPRIM,6001)
            WRITE (IMPRIM,6002)
         END IF
         WRITE (IMPRIM,1009)
         CALL LECTU3(1,IMPRE,NIVEA1,NIVEA2)
         IBACK = IBACK + 1
         WRITE (NFDATA,1207) IMPRE,NIVEA1,NIVEA2
         GO TO 3005
      ELSE IF ( TEXTE(1:4)                            .EQ. 'RETR' ) THEN
         IF ( DETAIL ) THEN
            WRITE (IMPRIM,6000)
            WRITE (IMPRIM,6001)
            WRITE (IMPRIM,6002)
            WRITE (IMPRIM,5400)
         END IF
         WRITE (IMPRIM,1010)
         CALL LECTU4(1,IMPRE,NIVEA1,NIVEA2,N)
         IBACK = IBACK + 1
         WRITE (NFDATA,1208) IMPRE,NIVEA1,NIVEA2,N
         GO TO 3005
      ELSE IF ( TEXTE(1:4)                            .EQ. 'AFFL' ) THEN
         IF ( DETAIL ) THEN
            WRITE (IMPRIM,6000)
            WRITE (IMPRIM,6001)
            WRITE (IMPRIM,6002)
            WRITE (IMPRIM,5415)
         END IF
         WRITE (IMPRIM,1011)
         CALL LECTU4(1,IMPRE,NIVEA1,NIVEA2,NQUAD)
         IBACK = IBACK + 1
         WRITE (NFDATA,1209) IMPRE,NIVEA1,NIVEA2,NQUAD
         IF ( DETAIL ) WRITE (IMPRIM,5430)
         WRITE (IMPRIM,1012)
         CALL LIBENT(N2)
         IBACK = IBACK + 1
         WRITE(NFDATA,1210) N2
         IF ( N2 .NE. 0 ) THEN
            IF ( DETAIL ) WRITE (IMPRIM,5445)
            DO 251 J2 = 1,N2
               WRITE (IMPRIM,1211) J2
               CALL LIBENT(NOSAT)
               IBACK = IBACK + 1
  251       WRITE(NFDATA,1212) NOSAT
         END IF
         GO TO 3005
      ELSE IF ( TEXTE(1:4)                            .EQ. 'ADPO' ) THEN
         IF ( DETAIL ) THEN
            WRITE (IMPRIM,6000)
            WRITE (IMPRIM,6001)
            WRITE (IMPRIM,6002)
            WRITE (IMPRIM,5460)
         END IF
      WRITE (IMPRIM,1013)
         CALL LECTU4(1,IMPRE,NIVEA1,NIVEA2,N1)
         CALL LECTU3(1,ISET,ISEQ,NOESOM)
         IBACK = IBACK + 2
         WRITE (NFDATA,1213) IMPRE,NIVEA1,NIVEA2,N1,ISET
         WRITE (NFDATA,1214) ISEQ,NOESOM
         GO TO 3005
      ELSE IF ( TEXTE(1:4) .EQ. 'RENE' .OR. TEXTE(1:4) .EQ. 'RENC'
     +     .OR. TEXTE(1:4) .EQ. 'REGU' .OR. TEXTE(1:4) .EQ. 'AIGU') THEN
         IF ( DETAIL ) THEN
            WRITE (IMPRIM,6000)
            WRITE (IMPRIM,6001)
            WRITE (IMPRIM,6002)
         END IF
         WRITE (IMPRIM,1009)
         CALL LECTU3(1,IMPRE,NIVEA1,NIVEA2)
         IBACK = IBACK + 1
         WRITE(NFDATA,1207) IMPRE,NIVEA1,NIVEA2
         GO TO 3005
      ELSE IF ( TEXTE(1:4)                            .EQ. 'COUL' ) THEN
         IF ( DETAIL ) THEN
            WRITE (IMPRIM,6000)
            WRITE (IMPRIM,6001)
            WRITE (IMPRIM,6002)
            WRITE (IMPRIM,5470)
         END IF
      WRITE (IMPRIM,1014)
         CALL LECTU3(1,IMPRE,NIVEA1,NIVEA2)
         CALL LIBENT(LVECT)
         CALL LIBMAJ(NOMCOU)
         CALL LIBENT(NLC)
         IF ( NLC .NE. 0 ) THEN
            CALL READRE(1,':COL',IACOL,NLC,M,IRET)
            DO 371 J=1,NLC
            WRITE (IMPRIM,1215) J
            CALL LIBENT( M( IACOL + J - 1 ) )
  371       CONTINUE
         END IF
         IBACK = IBACK + 2
         WRITE (NFDATA,1216) IMPRE,NIVEA1,NIVEA2,LVECT,NLC
         WRITE (NFDATA,1217) NOMCOU
         DO 372 J=1,NLC
            IBACK = IBACK + 1
            WRITE (NFDATA,'(I6,T41,A)') M( IACOL + J - 1 )
  372    CONTINUE
         GO TO 3005
      ELSE IF ( TEXTE(1:4)                            .EQ. 'SAUV' ) THEN
         ISAUV = .TRUE.
         IF ( DETAIL ) WRITE (IMPRIM,5595)
         WRITE (IMPRIM,1015)
         CALL LECTU2(1,IMPRE,NINOPO)
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NTNOPO)
         IBACK = IBACK + 3
         WRITE (NFDATA,1218) IMPRE,NINOPO,NTNOPO
         WRITE (NFDATA,1219) NOMFIC
         IF ( NTNOPO .GT. 0 ) THEN
            JBACK = 0
            CALL LITAB(NTNOPO,NFDATA,'NOPO',JBACK)
            IBACK = IBACK + JBACK
         END IF
         GO TO 3005
      ELSE IF ( TEXTE(1:4)                            .EQ. 'DESS' ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,5596)
         WRITE (IMPRIM,1016)
         CALL LECTU4(1,ITERM1,ITERM2,IOPT,NINOPO)
         IBACK = IBACK + 1
         WRITE (NFDATA,1220) ITERM1,ITERM2,IOPT,NINOPO
         GO TO 3005
      ELSE IF ( TEXTE(1:4)                            .EQ. 'EXTR' ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,5597)
         WRITE (IMPRIM,1017)
         CALL LIBENT(NINOPE)
         CALL LIBENT(NINOPS)
         CALL LIBENT(NBREF)
         WRITE (NFDATA,1221) NINOPE,NINOPS,NBREF
         DO 3333 JJ = 1 , NBREF
           WRITE(IMPRIM,5598) JJ
           CALL LIBENT(NREF)
           WRITE (NFDATA,1222) NREF
 3333    CONTINUE
         IBACK = IBACK + 1 + NREF
         GO TO 3005
      ELSE IF ( TEXTE(1:3)         .EQ. 'END' .OR. TEXTE(1:3) .EQ. 'FIN'
     +                                  .OR. TEXTE(1:1) .EQ. 'F'  ) THEN
   32    IF ( .NOT. ISAUV ) THEN
           IF (ILANG .EQ. 1) THEN
             IMESS=' --  EXIT WITHOUT CALLING SAUV '
           ELSE
             IMESS=' --  SORTIR SANS APPELER SAUV '
           END IF
           CALL REPONT(ILANG,ITEST,IMESS)
            IF ( .NOT. ITEST ) GO TO 3006
         END IF
         CLOSE (NFDATA)
         RETURN
      ELSE IF ( TEXTE(1:4)                            .EQ. 'LIRE' ) THEN
         IF ( DETAIL ) THEN
            WRITE (IMPRIM,6000)
            WRITE (IMPRIM,5830)
         END IF
         BACKSPACE NFDATA
         WRITE (IMPRIM,1018)
         CALL LIBENT(IMPRE)
         CALL LIBCAR(NOMFIC)
         NFIC = 39
         CALL TRUNIT (NFIC)
         CALL OUVRIR(NFIC,NOMFIC,'OLD',0,IOSTAT)
         IF ( IOSTAT .NE. 0 ) GO TO 3000
         ICONT  = .FALSE.
         NBLIGN = 0
  332    CONTINUE
         READ (NFIC,'(A)',END=333) LIGNE
         NBLIGN = NBLIGN + 1
         GO TO 332
  333    CONTINUE
         REWIND NFIC
         IF (NBLIGN .EQ. 0) THEN
            WRITE (IMPRIM,1019)
            GO TO 3000
         END IF
         WRITE(IMPRIM,5836) NBLIGN
         IF ( IMPRE .NE. 0 ) THEN
            IF (DETAIL) WRITE(IMPRIM,5831)
            WRITE(IMPRIM,1020)
            CALL LECTU2(1,NUML1,NUML2)
            NUML1 = MAX(1,NUML1)
            NUML2 = MIN(NUML2,NBLIGN)
         ELSE
            NUML1 = 0
            NUML2 = 0
         END IF
         LLU  = NBLIGN * 20
         IALU = 0
         CALL READRE(4,':LLU',IALU,LLU,M,IRET)
         CALL LIRFIC(NFIC,IMPRE,1,NBLIGN,NUML1,NUML2,M(IALU))
         CALL TUER(':LLU',M)
         IF (ILANG .EQ. 1) THEN
            IMESS=' --  BRING BACK LINES          '
         ELSE
             IMESS=' -- REPORTER DES LIGNES       '
         END IF
         CALL REPONT(ILANG,ITEST,IMESS)
         IF ( .NOT. ITEST ) GO TO 3000
         IF ( DETAIL ) THEN
            WRITE (IMPRIM,6000)
            WRITE (IMPRIM,5845)
         END IF
  337    CONTINUE
         WRITE (IMPRIM,1021)
         CALL LECTU3(1,IMPRE,NL1,NL2)
         IF (1 .GT. NL1) THEN
            IMPRE = MAX(1,IMPRE)
            NL1   = 1
         END IF
         IF (NBLIGN .LT. NL2) THEN
            IMPRE = MAX(1,IMPRE)
            NL2   = NBLIGN
         END IF
         CALL ECRFIC(NFDATA,IMPRE,1,NL1,NL2,M(IALU))
         IBACK = NL2 - NL1 + 1
         GO TO 3005
      ELSE IF ( TEXTE(1:4)                            .EQ. 'CONT' ) THEN
   34    IF ( DETAIL ) WRITE (IMPRIM,5855)
         IF (ILANG .EQ. 1) THEN
            IMESS=' -- NO CHECKING               '
         ELSE
            IMESS=' -- SUPPRIMER LES CONTROLES  '
         END IF
         CALL REPONT(ILANG,ITEST,IMESS)
         ICONT = .NOT. ITEST
         BACKSPACE NFDATA
      ELSE IF ( TEXTE(1:4)                            .EQ. 'INTR' ) THEN
         IF ( DETAIL ) THEN
            WRITE (IMPRIM,6000)
            WRITE (IMPRIM,5890)
         END IF
         WRITE (IMPRIM,1022)
         CALL LIBENT(IMPRE)
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NINOPO)
         WRITE (NFDATA,1223) IMPRE,NINOPO
         WRITE (NFDATA,1219) NOMFIC
         IBACK = IBACK + 2
         GO TO 3005
      ELSE IF ( TEXTE(1:4)                            .EQ. 'TUER' ) THEN
         IF ( DETAIL ) THEN
            WRITE (IMPRIM,6000)
            WRITE (IMPRIM,5865)
         END IF
         WRITE (IMPRIM,1023)
         CALL LIBENT(IMPRE)
         NBRE = 1
         WRITE (NFDATA,1224) IMPRE,NBRE
         IBACK = IBACK + 1
         CALL LIBENT(NINOPO)
         WRITE (NFDATA,1225) NINOPO
         IBACK = IBACK + 1
         GO TO 3005
      ELSE IF ( TEXTE(1:4)                            .EQ. 'IMPR' ) THEN
         IF ( DETAIL ) THEN
            WRITE (IMPRIM,6000)
            WRITE (IMPRIM,5900)
         END IF
         WRITE(IMPRIM,1023)
         CALL LECTU2(1,IMPRE,NINOPO)
         WRITE (NFDATA,1226) IMPRE,NINOPO
         IBACK = IBACK + 1
         GO TO 3005
      ELSE IF ( TEXTE(1:4)   .EQ. 'MENU' .OR. TEXTE(1:1) .EQ. '?' ) THEN
         BACKSPACE NFDATA
         CALL IMMENU(DETAIL)
      ELSE
         WRITE (IMPRIM,1024)
         BACKSPACE NFDATA
         CALL IMMENU(DETAIL)
      END IF
      GO TO 3000
C     ----------   ANNULATION EVENTUELLE DU PARAGRAPHE PRECEDENT   -----
 3005 IF (ILANG .EQ. 1) THEN
         IMESS=' --  DELETE                  '
      ELSE
         IMESS=' --  ANNULER                 '
      END IF
      CALL REPONT(ILANG,ITEST,IMESS)
      IF ( .NOT. ITEST ) GO TO 3000
 3006 CONTINUE
      DO 3007 J=1,IBACK
 3007 BACKSPACE NFDATA
      GO TO 3000
C
C     ------  INCLUDE FISHIER FORMAT ------
C
C1002 FORMAT(' --  NAME OF DATAFILE TO CREATE (A) ?')                   #GB
C1003 FORMAT(' --  KEYWORD ? ' )                                        #GB
C1004 FORMAT(' --  IMPRE NIVEAU NUDSD NBRELI NS1L ?')                   #GB
C1005 FORMAT(' --  IMAX NQUAD ?' )                                      #GB
C1006 FORMAT(' --  IMAX ?' )                                            #GB
C1007 FORMAT(' --  IMPRE NIVEAU NUDSD NBRELI NS1L ?')                   #GB
C1107 FORMAT(' --  IMPRE NIVEAU NUDSD NBRELI NPROPA ?')                 #GB
C1008 FORMAT(' --  IMPRE NIVEAU NCGE IREF ?')                           #GB
C1009 FORMAT(' --  IMPRE NIVEA1 NIVEA2 ?' )                             #GB
C1010 FORMAT(' --  IMPRE NIVEA1 NIVEA2 N ?')                            #GB
C1011 FORMAT(' --  IMPRE NIVEA1 NIVEA2 NQUAD ?' )                       #GB
C1012 FORMAT(' --  NSAT ?' )                                            #GB
C1013 FORMAT( ' --  IMPRE NIVEA1 NIVEA2 N1 ISET ISEQ NOESOM ?' )        #GB
C1014 FORMAT(' --  IMPRE NIVEA1 NIVEA2 LVECT  NOMCOU NLC ?'  )          #GB
C1015 FORMAT(' --  IMPRE NINOPO NOM_NOPO NTNOPO ?'  )                   #GB
C1016 FORMAT(' --  ITERM1 ITERM2 IOPT NINOPO ?' )                       #GB
C1017 FORMAT(' --  NINOPE NINOPS NBREF ?' )                             #GB
C1018 FORMAT(' --  IMPRE NOMFIC ?')                                     #GB
C1019 FORMAT(' %% THE FILE IS EMPTY'  )                                 #GB
C1020 FORMAT(' --  LIGNE1 LIGNE2 ?')                                    #GB
C1021 FORMAT(' --  IMPRE LIGNE1 LIGNE2 ?' )                             #GB
C1022 FORMAT( ' --  IMPRE NOM_NOPO NINOPO ?' )                          #GB
C1023 FORMAT(' -- IMPRE NINOPO ?' )                                     #GB
C1024 FORMAT(' %% KEYWORD UNKNOWN ')                                    #GB
C                                                                       #GB
C1101 FORMAT(' %% SPECIFY KEYWORD POINT BEFORE PLEASE')                 #GB
C1102 FORMAT(' %% SPECIFY KEYWORD LINE BEFORE PLEASE')                  #GB
C1103 FORMAT('COURBES')                                                 #GB
C                                                                       #GB
C1201 FORMAT(5I6,T41,'$ IMPRE NIVEAU NUDSD NBRELI NS1L' )               #GB
C1202 FORMAT('--  NOLO(',I3,') ?')                                      #GB
C1203 FORMAT(2I6,T41,'$ IMAX NQUAD')                                    #GB
C1204 FORMAT(I6,T41,'$ IMAX')                                           #GB
C1205 FORMAT(5I6,T41,'$ IMPRE NIVEAU NUDSD NBRELI NS1L')                #GB
C1305 FORMAT(5I6,T41,'$ IMPRE NIVEAU NUDSD NBRELI NPROPA')              #GB
C1206 FORMAT(4I6,T41,'$ IMPRE NIVEAU NCGE IREF' )                       #GB
C1207 FORMAT(3I6,T41,'$ IMPRE NIVEA1 NIVEA2 ' )                         #GB
C1208 FORMAT(4I6,T41,'$ IMPRE NIVEA1 NIVEA2 N')                         #GB
C1209 FORMAT(4I6,T41,'$ IMPRE NIVEA1 NIVEA2 NQUAD' )                    #GB
C1210 FORMAT(I6,T41,'$ NSAT')                                           #GB
C1211 FORMAT(' -- NOSAT(',I3,') ?')                                     #GB
C1212 FORMAT(I6,T41,'$ NOSAT' )                                         #GB
C1213 FORMAT(5I6,T41,'$ IMPRE NIVEA1 NIVEA2 N1 ISET' )                  #GB
C1214 FORMAT(2I6,T41,'$ ISEQ NOESOM')                                   #GB
C1215 FORMAT(' --  CURVE REFERENCE ', I3,' ? ' )                        #GB
C1216 FORMAT(5I6,T41,'$ IMPRE NIVEA1 NIVEA2 LVECT NLC' )                #GB
C1217 FORMAT(A,T41,'$ NAME OF TABLE')                                   #GB
C1218 FORMAT(3I6,T41,'$ IMPRE NINOPO NTNOPO' )                          #GB
C1219 FORMAT(1X,A,T41,'$ FILE NAME')                                    #GB
C1220 FORMAT(4I6,T41,'$ ITERM1 ITERM2 IOPT NINOPO' )                    #GB
C1221 FORMAT(3I6,T41,'$ NINOPE NINOPS NBREF ?' )                        #GB
C1222 FORMAT(I6,T41,'$ REFERENCE ?')                                    #GB
C1223 FORMAT(2I6,T41,'$ IMPRE NINOPO ( D.S. EXTERIOR )')                #GB
C1224 FORMAT(2I6,T41,'$ IMPRE NUMBER OF D.S. NOPO IN C.M. TO ERASE')    #GB
C1225 FORMAT(I6,T41,'$ LEVEL'  )                                        #GB
C1226 FORMAT(2I6,T41,'$ IMPRE NINOPO '  )                               #GB
C                                                                       #GB
C5000 FORMAT(79('*')/' CONVERSATIONAL CREATION OF DATA IN APNOPO'       #GB
C    +      /79('*'))                                                   #GB
C5005 FORMAT('''',17A4,'''')                                            #GB
C5006 FORMAT('''',A,'''')                                               #GB
C5035 FORMAT(10I6)                                                      #GB
C5055 FORMAT(6E13.5E2)                                                  #GB
C6000 FORMAT(' PRINT PARAMETRE                             (I)  IMPRE') #GB
C6001 FORMAT(' LEVEL OF INITIAL MESH                       (I)  NIVEAU')#GB
C6002 FORMAT(' LEVEL OF RESULTING MESH                     (I)  NIVEAU')#GB
C5160 FORMAT(' SUB-DOMAIN OF AREA TO MESH                  (I)  NUDSD'/ #GB
C    +       ' NUMBER OF LINES OF THE COMPLETE CONTOUR     (I)  NBRELI'/#GB
C    +       ' DIRECTION OF LINE 1 OF THE CONTOUR          (I)  NS1L'/  #GB
C    +       '   1 IF IT RUNS FROM NEXTR1 TO NEXTR2'/                   #GB
C    +       '  -1 IF NOT '/                                            #GB
C    +       ' **  THE CONTOUR RUNS IN POSITIVE DIRECTION !')           #GB
C5161 FORMAT(' SUB-DOMAIN OF AREA TO MESH                  (I)  NUDSD'/ #GB
C    +       ' NUMBER OF LINES OF THE COMPLETE CONTOUR     (I)  NBRELI'/#GB
C    +       ' PROPAGATION: TYPE AND COEFFICIENT           (I)  NPROPA'/#GB
C    +       ' ( 1. IS ADVISED )')                                      #GB
C5166 FORMAT(' %% THE SUB-DOMAIN NUMBER MUST BE POSITIVE'/              #GB
C    +       '    RE-ENTER THE NUMBER (NUDSD) ?')                       #GB
C5175 FORMAT(' NUMBER OF EACH CONTOUR LINE                 (I)  NOLO '/ #GB
C    +       ' **REMEMBER: THE CONTOUR RUNS IN A POSITIVE DIRECTION')   #GB
C5184 FORMAT(' $ LIST OF THE CONTOUR LINES :')                          #GB
C5185 FORMAT(10I6)                                                      #GB
C5190 FORMAT(' NUMBER OF POINTS ON EDGE 1 OF QUADRILATERAL (I)  IMAX'/  #GB
C    +       ' MESH USING TRIANGLES    ( 0 , -1 , -2 )     (I)  NQUAD'/ #GB
C    +       '      USING QUADRANGLES  ( 1 )')                          #GB
C5191 FORMAT(' NUMBER OF POINTS ON THE EDGES OF TRIANGLE   (I)  IMAX')  #GB
C5246 FORMAT(' POINT    : 1 , SEGMENT    :   2 '/                       #GB
C    +       ' TRIANGLE : 3 , QUADRANGLE :   4 ... (UNIT)  (I)  NCGE'/  #GB
C    +       ' NO REFERENCE (0) OR REFERENCE (1)           (I)  IREF')  #GB
C5400 FORMAT(' PARAMETER OF SUBDIVISION OF EACH ELEMENT    (I)  N')     #GB
C5415 FORMAT(' QUADRILATERAL NOT ALLOWED 0 , 1 OTHERWISE   (I)  NQUAD') #GB
C5430 FORMAT(' NUMBER OF VERTICES TO PROCESS               (I)  NSAT')  #GB
C5445 FORMAT(' FOR EACH: NUMBER OF THE VERTEX TO PROCESS   (I)  NOSAT') #GB
C5460 FORMAT(' NUMBER OF NODES/EDGE (WITHOUT EXTREMITIES)  (I)  N1'/    #GB
C    +       ' NUMBER OF INTERNAL NODES PER TRIANGLE       (I)  ISET'/  #GB
C    +       ' NUMBER OF INTERNAL NODES PER QUADRILATERAL  (I)  ISEQ'/  #GB
C    +       ' THE VERTICES ARE AT THE NODES ==> 1         (I)  NOESOM'/#GB
C    +       ' THE VERTICES ARE NOT AT THE NODES ==> 0 ')               #GB
C5470 FORMAT(' MAXIMUM NUMBER OF ELEMENTS PER COLOUR       (I)  LVECT'/ #GB
C    +       ' NAME OF THE ASSOCIATED TABLE                (A)  NOMCOU'/#GB
C    +       ' NUMBER OF CURVED LINES                      (I)  NLC')   #GB
C5595 FORMAT(' PRINT PARAMETER OF THE D.S. (0 TO 10)        (I)  IMPRE'/#GB
C    +      ' LEVEL OF THE D.S.                            (I)  NINOPO'/#GB
C    +      ' RESULTS FILE NAME                            (A)  NOM '/  #GB
C    +      ' NUMBER OF TABLES ASSOCIATED WITH THIS D.S  . (I)  NTNOPO'/#GB
C    +      ' **  GENERALY NTNOPO = 0 ')                                #GB
C5596 FORMAT(' ''GRAPHICS'' PERIPHERAL ( PARAMETRE 1 )    (I)  ITERM1'  #GB
C    +      /' DITTO ( PARAMETRE 2 )                      (I)  ITERM2'/ #GB
C    +       ' PLOT OPTION ( 1 TO 4 )                     (I)  IOPT '/  #GB
C    +       ' LEVEL OF THE D.S. TO PLOT                  (I)  NINOPO'/ #GB
C    +       ' **  THE D.S. IS IN CENTRAL MEMORY ')                     #GB
C5597 FORMAT( ' LEVEL OF THE INITIAL MESH                 (I)  NINOPE'/ #GB
C    +        ' LEVEL OF THE RESULTING MESH               (I)  NINOPS'/ #GB
C    +        ' NUMBER OF REFERENCE NUMBERS TO EXTRACT    (I)  NBREF '/)#GB
C5598 FORMAT('  REFERENCE NUMBER ',I3)                                  #GB
C5820 FORMAT(' **  INCLUDE FUNCTION FFRONT IN THE CALL TO APNOPO',      #GB
C    +       ' IF NECESSARY')                                           #GB
C5825 FORMAT(' -- ARE YOU USING THE FUNCTION PARSER (YES-NO-?) ?')      #GB
C5827 FORMAT(' **  TO PROJECT ON THE CONTOUR LINES'/                    #GB
C    +'     KEYWORD ''LIGN'' : CONSTRUCTION OF CHARACTERISTIC LINES'    #GB
C    +/'     KEYWORD ''RETR'' : RETRIANGULATION OF A MESH'/             #GB
C    +' **  ONE CAN USE THE FUNCTION PARSER '/                          #GB
C    +'     OR SUPPLY SUBROUTINE FFRONT(I,X,Y) ')                       #GB
C5830 FORMAT(' NAME OF INPUT DATA FILE                     (A)  NOMFIC')#GB
C5831 FORMAT(' NUMBER OF THE FIRST LINE TO READ            (I)  LIGNE1'/#GB
C    +       ' NUMBER OF THE LAST LINE TO READ             (I)  LIGNE2')#GB
C5836 FORMAT(' **  THE FILE CONTAINS ',I6,' LINES')                     #GB
C5845 FORMAT(' NUMBER OF THE FIRST LINE TO PROCESS         (I)  LIGNE1'/#GB
C    +       ' NUMBER OF THE LAST LINE TO PROCESS          (I)  LIGNE2')#GB
C5855 FORMAT(' **  THE CONTROLES ARE CHECKING THE COHERENCE OF YOUR'/   #GB
C    +       ' DATA    ( VALUES - ORDER - .... ETC ) ')                 #GB
C5865 FORMAT(' LEVEL OF THE D.S. TO ERASE FROM C.M.        (I)  NINOPO')#GB
C5890 FORMAT(' NAME OF THE D.S. NOPO FILE                  (A)  NOMFIC'/#GB
C    +,      ' LEVEL OF THIS D.S.                          (I)  NINOPO'/#GB
C    +,      ' **  NINOPO IS EVEDENTLY A NUMBER NOT YET USED')          #GB
C5900 FORMAT(' LEVEL OF THIS D.S.                          (I)  NINOPO'/#GB
C    +,      ' **  THE D.S. IS EVEDENTLY IN CENTRAL MEMORY')            #GB
C
 1002 FORMAT(' --  NOM DU FICHIER DE COMMANDES A CREER (A) ?')          #F
 1003 FORMAT(' --  MOT CLEF ? ' )                                       #F
 1004 FORMAT(' --  IMPRE NIVEAU NUDSD NBRELI NS1L ?')                   #F
 1005 FORMAT(' --  IMAX NQUAD ?' )                                      #F
 1006 FORMAT(' --  IMAX ?' )                                            #F
 1007 FORMAT(' --  IMPRE NIVEAU NUDSD NBRELI NS1L ?')                   #F
 1107 FORMAT(' --  IMPRE NIVEAU NUDSD NBRELI NPROPA ?')                 #F
 1008 FORMAT(' --  IMPRE NIVEAU NCGE IREF ?')                           #F
 1009 FORMAT(' --  IMPRE NIVEA1 NIVEA2 ?' )                             #F
 1010 FORMAT(' --  IMPRE NIVEA1 NIVEA2 N ?')                            #F
 1011 FORMAT(' --  IMPRE NIVEA1 NIVEA2 NQUAD ?' )                       #F
 1012 FORMAT(' --  NSAT ?' )                                            #F
 1013 FORMAT( ' --  IMPRE NIVEA1 NIVEA2 N1 ISET ISEQ NOESOM ?' )        #F
 1014 FORMAT(' --  IMPRE NIVEA1 NIVEA2 LVECT  NOMCOU NLC ?'  )          #F
 1015 FORMAT(' --  IMPRE NINOPO NOM_NOPO NTNOPO ?'  )                   #F
 1016 FORMAT(' --  ITERM1 ITERM2 IOPT NINOPO ?' )                       #F
 1017 FORMAT(' --  NINOPE NINOPS NBREF ?' )                             #F
 1018 FORMAT(' --  IMPRE NOMFIC ?')                                     #F
 1019 FORMAT(' %% LE FICHIER EST VIDE'  )                               #F
 1020 FORMAT(' --  LIGNE1 LIGNE2 ?')                                    #F
 1021 FORMAT(' --  IMPRE LIGNE1 LIGNE2 ?' )                             #F
 1022 FORMAT( ' --  IMPRE NOM_NOPO NINOPO ?' )                          #F
 1023 FORMAT(' -- IMPRE NINOPO ?' )                                     #F
 1024 FORMAT(' %% MOT CLE INCONNU ')                                    #F
                                                                        #F
 1101 FORMAT(' %%  PASSER PAR LE MOT CLEF POINT AVANT S.V.P.')          #F
 1102 FORMAT(' %%  PASSER PAR LE MOT CLEF LIGNE AVANT S.V.P.')          #F
 1103 FORMAT('COURBES')                                                 #F
                                                                        #F
 1201 FORMAT(5I6,T41,'$ IMPRE NIVEAU NUDSD NBRELI NS1L' )               #F
 1202 FORMAT('--  NOLO(',I3,') ?')                                      #F
 1203 FORMAT(2I6,T41,'$ IMAX NQUAD')                                    #F
 1204 FORMAT(I6,T41,'$ IMAX')                                           #F
 1205 FORMAT(5I6,T41,'$ IMPRE NIVEAU NUDSD NBRELI NS1L')                #F
 1305 FORMAT(5I6,T41,'$ IMPRE NIVEAU NUDSD NBRELI NPROPA')              #F
 1206 FORMAT(4I6,T41,'$ IMPRE NIVEAU NCGE IREF' )                       #F
 1207 FORMAT(3I6,T41,'$ IMPRE NIVEA1 NIVEA2 ' )                         #F
 1208 FORMAT(4I6,T41,'$ IMPRE NIVEA1 NIVEA2 N')                         #F
 1209 FORMAT(4I6,T41,'$ IMPRE NIVEA1 NIVEA2 NQUAD' )                    #F
 1210 FORMAT(I6,T41,'$ NSAT')                                           #F
 1211 FORMAT(' -- NOSAT(',I3,') ?')                                     #F
 1212 FORMAT(I6,T41,'$ NOSAT' )                                         #F
 1213 FORMAT(5I6,T41,'$ IMPRE NIVEA1 NIVEA2 N1 ISET' )                  #F
 1214 FORMAT(2I6,T41,'$ ISEQ NOESOM')                                   #F
 1215 FORMAT(' --  REFERENCE DE LA COURBE ', I3,' ? ' )                 #F
 1216 FORMAT(5I6,T41,'$ IMPRE NIVEA1 NIVEA2 LVECT NLC' )                #F
 1217 FORMAT(A,T41,'$ NOM DU TABLEAU')                                  #F
 1218 FORMAT(3I6,T41,'$ IMPRE NINOPO NTNOPO' )                          #F
 1219 FORMAT(1X,A,T41,'$ NOM FICHIER')                                  #F
 1220 FORMAT(4I6,T41,'$ ITERM1 ITERM2 IOPT NINOPO' )                    #F
 1221 FORMAT(3I6,T41,'$ NINOPE NINOPS NBREF ?' )                        #F
 1222 FORMAT(I6,T41,'$ REFERENCE ?')                                    #F
 1223 FORMAT(2I6,T41,'$ IMPRE NINOPO ( SD EXTERIEURE )')                #F
 1224 FORMAT(2I6,T41,'$ IMPRE  NOMBRE DE SD NOPO EN MC A TUER')         #F
 1225 FORMAT(I6,T41,'$ NIVEAU'  )                                       #F
 1226 FORMAT(2I6,T41,'$ IMPRE NINOPO '  )                               #F
                                                                        #F
 5000 FORMAT(79('*')/' CREATION CONVERSATIONNELLE DES DONNEES DE APNOPO'#F
     +      /79('*'))                                                   #F
 5005 FORMAT('''',17A4,'''')                                            #F
 5006 FORMAT('''',A,'''')                                               #F
 5035 FORMAT(10I6)                                                      #F
 5055 FORMAT(6E13.5E2)                                                  #F
 6000 FORMAT(' PARAMETRE D''IMPRESSION                      (I)  IMPRE')#F
 6001 FORMAT(' NIVEAU DU MAILLAGE INITIAL                  (I)  NIVEAU')#F
 6002 FORMAT(' NIVEAU DU MAILLAGE RESULTAT                 (I)  NIVEAU')#F
 5160 FORMAT(' SOUS-DOMAINE DE LA PARTIE A MAILLER         (I)  NUDSD'/ #F
     +       ' NOMBRE DE LIGNES DE SON CONTOUR COMPLET     (I)  NBRELI'/#F
     +       ' SENS DE PARCOURS DE LA LIGNE 1 DU CONTOUR   (I)  NS1L'/  #F
     +       '   1 SI ELLE EST PARCOURUE DE NEXTR1 VERS NEXTR2'/        #F
     +       '  -1 SINON '/                                             #F
     +       ' **  LE CONTOUR EST PARCOURU DANS LE SENS DIRECT !')      #F
 5161 FORMAT(' SOUS-DOMAINE DE LA PARTIE A MAILLER         (I)  NUDSD'/ #F
     +       ' NOMBRE DE LIGNES DE SON CONTOUR COMPLET     (I)  NBRELI'/#F
     +       ' PROPAGATION: TYPE ET COEFFICIENT            (I)  NPROPA'/#F
     +       ' ( 1. EST SUGERE )')                                      #F
 5166 FORMAT(' %% LE NUMERO DE SOUS-DOMAINE DOIT ETRE POSITIF'/         #F
     +       '    REDONNER SA VALEUR (NUDSD) ?')                        #F
 5175 FORMAT(' NUMERO DE CHAQUE LIGNE DU CONTOUR           (I)  NOLO '/ #F
     +       ' ** RAPPEL : LE CONTOUR EST PARCOURU DANS LE SENS DIRECT')#F
 5184 FORMAT(' $ LISTE DES LIGNES DU CONTOUR :')                        #F
 5185 FORMAT(10I6)                                                      #F
 5190 FORMAT(' NOMBRE DE POINTS DU COTE 1 DU QUADRILATERE  (I)  IMAX'/  #F
     +       ' MAILLAGE EN TRIANGLES    ( 0 , -1 , -2 )    (I)  NQUAD'/ #F
     +       '          EN QUADRANGLES  ( 1 )')                         #F
 5191 FORMAT(' NOMBRE DE POINTS SUR LES COTES DU TRIANGLE  (I)  IMAX')  #F
 5246 FORMAT(' POINT    : 1 , SEGMENT    :   2 '/                       #F
     +       ' TRIANGLE : 3 , QUADRANGLE :   4 ... (UNITE) (I)  NCGE'/  #F
     +       ' PAS DE REFERENCE (0) OU REFERENCE (1)       (I)  IREF')  #F
 5400 FORMAT(' PARAMETRE DE SUBDIVISION DE CHAQUE ELEMENT  (I)  N')     #F
 5415 FORMAT(' QUADRILATERE INTERDIT 0 , 1 SINON           (I)  NQUAD') #F
 5430 FORMAT(' NOMBRE DE SOMMETS A TRAITER                 (I)  NSAT')  #F
 5445 FORMAT(' POUR CHACUN : NUMERO DU SOMMET A TRAITER    (I)  NOSAT') #F
 5460 FORMAT(' NOMBRE DE NOEUDS / ARETE (HORS EXTREMITES)  (I)  N1'/    #F
     +       ' NOMBRE DE NOEUDS INTERNES PAR TRIANGLE      (I)  ISET'/  #F
     +       ' NOMBRE DE NOEUDS INTERNES PAR QUADRILATERE  (I)  ISEQ'/  #F
     +       ' LES SOMMETS SONT DES NOEUDS ==> 1           (I)  NOESOM'/#F
     +       ' LES SOMMETS NE SONT PAS DES NOEUDS ==> 0 ')              #F
 5470 FORMAT(' NOMBRE MAXIMUM D''ELEMENTS PAR COULEUR       (I)  LVECT'/#F
     +       ' NOM DU TABLEAU ASSOCIE                      (A)  NOMCOU'/#F
     +       ' NOMBRE DE LIGNES COURBES                    (I)  NLC')   #F
 5595 FORMAT(' PARAMETRE D''IMPRESSION DE LA S.D. ( 0 10 ) (I)  IMPRE'/ #F
     +      ' NIVEAU DE LA S.D.                           (I)  NINOPO'/ #F
     +      ' NOM DU FICHIER RESULTAT                     (A)  NOM '/   #F
     +      ' NOMBRE DE TABLEAUX ASSOCIES A CETTE S.D.    (I)  NTNOPO'/ #F
     +      ' **  GENERALEMENT NTNOPO = 0 ')                            #F
 5596 FORMAT(' PERIFERIQUE ''GRAPHIQUE'' ( PARAMETRE 1 )    (I)  ITERM1'#F
     +     /' IDEM ( PARAMETRE 2 )                        (I)  ITERM2'/ #F
     +      ' OPTION DE TRACE ( 1 A 4 )                   (I)  IOPT '/  #F
     +      ' NIVEAU DE LA S.D. A DESSINER                (I)  NINOPO'/ #F
     +      ' **  LA S.D. EST EN MEMOIRE CENTRALE ')                    #F
 5597 FORMAT( ' NIVEAU DU MAILLAGE INITIAL                 (I)  NINOPE'/#F
     +        ' NIVEAU DU MAILLAGE RESULTAT                (I)  NINOPS'/#F
     +       ' NOMBRE DE NUMEROS DE REFERENCE A EXTRAIRE  (I)  NBREF '/)#F
 5598 FORMAT('  REFERENCE NUMERO ',I3)                                  #F
 5820 FORMAT(' **  JOINDRE LA FUNCTION FFRONT A L''APPEL DE APNOPO',    #F
     +       ' SI BESOIN EST')                                          #F
 5825 FORMAT(' --  UTILISER LES FONCTIONS INTERPRETEES (OUI-NON-?) ?')  #F
 5827 FORMAT(' **  POUR PROJETER SUR LES LIGNES DU CONTOUR'/            #F
     +'     MOT-CLE ''LIGN'' : CONSTRUCTION DES LIGNES CARACTERISTIQUES'#F
     +/'     MOT-CLE ''RETR'' : RETRIANGULATION D''UN MAILLAGE'/        #F
     +' **  ON PEUT UTILISER LES FONCTIONS INTERPRETEES '/              #F
     +'     OU FOURNIR LA SUBROUTINE FFRONT(I,X,Y) ')                   #F
 5830 FORMAT(' NOM DU FICHIER A LIRE                       (A)  NOMFIC')#F
 5831 FORMAT(' NUMERO DE LA PREMIERE LIGNE A LIRE          (I)  LIGNE1'/#F
     +       ' NUMERO DE LA DERNIERE LIGNE A LIRE          (I)  LIGNE2')#F
 5836 FORMAT(' **  LE FICHIER CONTIENT ',I6,' LIGNES')                  #F
 5845 FORMAT(' NUMERO DE LA PREMIERE LIGNE A REPORTER      (I)  LIGNE1'/#F
     +       ' NUMERO DE LA DERNIERE LIGNE A REPORTER      (I)  LIGNE2')#F
 5855 FORMAT(' **  LES CONTROLES TESTENT LA COHERENCE DE VOS DONNEES'/  #F
     +       '     ( VALEURS - ORDRE - .... ETC ) ')                    #F
 5865 FORMAT(' NIVEAU DE LA S.D. A TUER EN M.C.            (I)  NINOPO')#F
 5890 FORMAT(' NOM DU FICHIER DE LA S.D. NOPO              (A)  NOMFIC'/#F
     +,      ' NIVEAU DE CETTE S.D.                        (I)  NINOPO'/#F
     +,      ' **  NINOPO EST EVIDEMMENT UNE VALEUR NON DEJA EMPLOYEE') #F
 5900 FORMAT(' NIVEAU DE CETTE S.D.                        (I)  NINOPO'/#F
     +,      ' **  LA SD EST EVIDEMMENT EN MEMOIRE CENTRALE')           #F
C
      END  
