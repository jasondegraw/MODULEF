      SUBROUTINE CNVAP3(M,NOMFIC)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ** SOUS-PROGRAMME MIS DANS CONW CAR APPEL DE MA23DW
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE APNOP3
C  ---
C  PARAMETRE D'ENTREE :  M         : SUPER-TABLEAU
C  ------------------
C  PARAMETRE DE SORTIE :  NOMFIC   : NOM DU FICHIER DE DONNEES
C  -------------------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :  P-L GEORGE     INRIA 85
C  ....................................................................
      PARAMETER (LMTCL1=5,LMTCL2=13,LMTCL3=13)
      CHARACTER*4 MOTCL1(LMTCL1),MOTCL2(LMTCL2),MOTCL3(LMTCL3),OUINON
      CHARACTER*68 TEXTE,NOMFIC*72,NOMCOU*68
      EXTERNAL XYZ23,XYZ33
      LOGICAL ITEST,ISORT,ICONT,DETAIL,IPOIN,ISAUV,IINTR
      DIMENSION NB(3),IBUF(18),XBUF(15),M(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /TRAVA1/ NTITRE(20),NN2(2),NOMCRE(6),IFIL(5)
      DATA MOTCL1/'POIN','MANU','OBJE','MA23','SU23'/
      DATA MOTCL2/'TRAN','ROTA','SYMD','SYMP','DILA','RECO','Q4T ',
     +            'RETR','TETR','ADPO','RENC','RENE','COUL'/
      DATA MOTCL3/'SAUV','FIN ','F   ','LIRE','CONT','INTR','TUER',
     +            'IMPR','MENU','?   ','NUME','DESS','EXTR'/
C  ....................................................................
C    INITIALISATION  ET INDICATEUR DE PASSAGE
C    ----------------------------------------
      IPOIN = .FALSE.
      ISAUV = .FALSE.
      ICONT = .TRUE.
      IINTR = .FALSE.
      WRITE (IMPRIM,5000)
      NB(1) = LMTCL1
      NB(2) = LMTCL2
      NB(3) = LMTCL3
C
C   NOM
C   ---
  300 CONTINUE
      WRITE (IMPRIM,5040)
      CALL LIBCAR(NOMFIC)
      NFDATA = 37
      CALL TRUNIT (NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
      CALL SAVDAT(NFDATA,NOMFIC)
      WRITE(IMPRIM,5002)
      WRITE(NFDATA, 5005) ( NTITRE(J),J=1,17)
C
  304 CONTINUE
      WRITE (IMPRIM,5826)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 304
      IF ( ITEST ) CALL CNVMA4
  301 CONTINUE
C
C    LECTURE D' UN MOT CLEF
C    ----------------------
 3000 IBACK = 0
      WRITE (IMPRIM,5001)
      CALL LIBMAJ(TEXTE)
      DO 3001 J=1,3
         DO 3001 J1 = 1,NB(J)
            NOMCLE = J1
            ILIST   = J
            IF ( J .EQ. 1 ) THEN
               IF ( TEXTE(1:4) .EQ. MOTCL1(J1) ) GO TO 3002
            ELSE IF ( J .EQ. 2 ) THEN
               IF ( TEXTE(1:4) .EQ. MOTCL2(J1) ) GO TO 3002
            ELSE IF ( J .EQ. 3 ) THEN
               IF ( TEXTE(1:4) .EQ. MOTCL3(J1) ) GO TO 3002
            END IF
 3001 CONTINUE
      WRITE (IMPRIM,5050)
      ILIST = 100
 3002 CONTINUE
      DETAIL = .FALSE.
      IF( TEXTE(1:4) .EQ. 'FIN ' .OR. TEXTE(1:4) .EQ. 'CONT'
     +        .OR. TEXTE(1:4) .EQ. 'F   ' ) GO TO 3003
      WRITE (IMPRIM,5685)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,DETAIL,ISORT)
      IF ( ISORT ) GO TO 3002
 3003 CONTINUE
      IF (ILIST .EQ. 100) GO TO 38
      IBACK = IBACK + 1
      WRITE(NFDATA,5006) TEXTE
C
C    AIGUILLAGE SELON NOMCLE ET ILIST
C    --------------------------------
      IF ( ILIST .EQ. 1 ) THEN
         GO TO (11,16,17,18,19),NOMCLE
      ELSE IF ( ILIST .EQ. 2 ) THEN
              GO TO (21,21,21,21,21,21,25,24,25,26,27,27,28),NOMCLE
      ELSE IF ( ILIST .EQ. 3 ) THEN
              GO TO (31,32,32,33,34,35,36,37,38,38,21,40,41),NOMCLE
      END IF
C
C    MOT CLEF 'POIN'
C    --------------
   11 CALL CNVA3P(M,M,NFDATA,DETAIL,NPOINT,ICONT,IBACK)
      IF ( IBACK .NE. 0 ) GO TO 3006
      IPOIN = .TRUE.
      GO TO 3000
C
C    MOT CLEF 'MANU'
C    --------------
   16 IF ( ICONT ) THEN
         IF ( .NOT. IPOIN ) THEN
            WRITE (IMPRIM,5150) ' POIN '
            BACKSPACE NFDATA
            GO TO 3000
         END IF
      END IF
      CALL CNVA3C(M,M,NFDATA,DETAIL,NPOINT,ICONT,IBACK)
      IF ( IBACK .NE. 0 ) GO TO 3006
      GO TO 3000
C
C    MOT CLE 'OBJE'
C    --------------
   17 IF ( DETAIL ) WRITE (IMPRIM,5246)
      WRITE (IMPRIM,5247)
      CALL LECTU4(1,IBUF(1),IBUF(2),IBUF(3),IBUF(4))
      IBACK = IBACK + 1
      WRITE(NFDATA, 5248) (IBUF(J2),J2=1,4)
      GO TO 3005
C
C    MOT CLE 'MA23'
C    -------------
   18 IOPT = 1
      IF ( .NOT. ICONT ) GO TO 181
      IF ( .NOT. IINTR ) THEN
         WRITE (IMPRIM,5150) ' INTR '
         BACKSPACE NFDATA
         GO TO 3000
      END IF
  181 CONTINUE
      ICALL = 1
      CALL MA23DW(M,M,ICALL,NFDATA,IBACK,XYZ23,XYZ33)
      GO TO 3005
C
C   MOT LCE 'SU23'
C   -------------
   19 CONTINUE
      IF ( .NOT. ICONT ) GO TO 191
      IF ( .NOT. IINTR ) THEN
         WRITE (IMPRIM,5150) ' INTR '
         BACKSPACE NFDATA
         GO TO 3000
      END IF
  191 CONTINUE
      IF ( DETAIL ) WRITE (IMPRIM,5270)
      WRITE (IMPRIM,5275)
      CALL LECTU3(1,IBUF(1),IBUF(2),IBUF(3))
      IBACK = IBACK + 1
      WRITE(NFDATA, 5280) (IBUF(J2),J2=1,3)
  192 WRITE (IMPRIM,5272)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 192
      IF ( ITEST ) THEN
          INTER = 1
          WRITE (NFDATA,5282) INTER
          IBACK = IBACK + 1
          IOPT  = 0
          CALL F2D3IN(M,NFDATA,IOPT,IBACK)
      ELSE
          INTER = 0
          WRITE (NFDATA,5282) INTER
          IBACK = IBACK + 1
          WRITE (IMPRIM,5273)
      END IF
      GO TO 3005
C
C    MOT CLEF 'TRAN'  'ROTA'  'SYMD'  'DILA'  'RECO'  'NUME'
C    ------------------------------------------------------
   21 CALL CNVA3G(M,M,NFDATA,DETAIL,ILIST,NOMCLE,ICONT,IBACK)
      GO TO 3005
C
C    MOT CLEF 'RETR'
C    --------------
   24 IF ( DETAIL ) THEN
         WRITE (IMPRIM,5270)
         WRITE (IMPRIM,5271)
      END IF
      WRITE (IMPRIM,5276)
      CALL LECTU4(1,IBUF(1),IBUF(2),IBUF(3),IBUF(4))
      IBACK = IBACK + 1
      WRITE(NFDATA, 5281) (IBUF(J2),J2=1,4)
      GO TO 3005
C
C    MOT CLEF 'TETR'  OU 'Q4T '
C    -------------------------
   25 IF ( DETAIL ) WRITE (IMPRIM,5270)
      WRITE (IMPRIM,5275)
      CALL LECTU3(1,IBUF(1),IBUF(2),IBUF(3))
      IBACK = IBACK + 1
      WRITE(NFDATA, 5280) (IBUF(J2),J2=1,3)
      GO TO 3005
C
C    MOT CLEF 'ADPO'
C    ---------------
   26 IF ( DETAIL ) WRITE (IMPRIM,5460)
      WRITE (IMPRIM,5465)
      DO 261 J2=1,10
         CALL LIBENT(IBUF(J2))
  261 CONTINUE
      IBACK = IBACK + 2
      WRITE(NFDATA, 5470) (IBUF(J2),J2=1,10)
      GO TO 3005
C
C    MOT CLEF 'RENC' ET 'RENE'
C    ------------------------
   27 IF ( DETAIL ) WRITE (IMPRIM,5270)
      WRITE (IMPRIM,5275)
      CALL LECTU3(1,IBUF(1),IBUF(2),IBUF(3))
      IBACK = IBACK + 1
      WRITE(NFDATA, 5280) (IBUF(J2),J2=1,3)
      GO TO 3005
C
C    MOT CLE 'COUL'
C    -------------
   28 CONTINUE
      IF ( DETAIL ) WRITE (IMPRIM,7000)
      WRITE (IMPRIM,99) ' --  IMPRE NIVEA1 NIVEA2 LVECT  NOMCOU NLC
     + ?'
      CALL LECTU3(1,IMPRE,NIVEA1,NIVEA2)
      CALL LIBENT(LVECT)
      CALL LIBMAJ(NOMCOU)
      CALL LIBENT(NLC)
      IF ( NLC .NE. 0 ) THEN
         CALL READRE(1,':COL',IACOL,NLC,M,IRET)
         DO 371 J=1,NLC
            WRITE (IMPRIM,'(A29,I3,A)') ' --  REFERENCE DE LA SURFACE ',
     +      J,' ? '
            CALL LIBENT( M( IACOL + J - 1 ) )
  371    CONTINUE
      END IF
      IBACK = IBACK + 2
      WRITE (NFDATA,'(5I6,T41,A)') IMPRE,NIVEA1,NIVEA2,LVECT,
     +         NLC, '$ IMPRE NIVEA1 NIVEA2 LVECT NLC'
      WRITE (NFDATA,'(A,T41,A)') NOMCOU,'$ NOM DU TABLEAU'
      DO 372 J=1,NLC
         IBACK = IBACK + 1
         WRITE (NFDATA,'(I6,T41,A)') M( IACOL + J - 1 )
  372 CONTINUE
      GO TO 3005
C
C    MOT CLEF 'SAUV'
C    --------------
   31 CONTINUE
      ISAUV = .TRUE.
      IF ( DETAIL ) WRITE (IMPRIM,5595)
      WRITE (IMPRIM,5600)
      CALL LECTU2(1,IBUF(1),IBUF(2))
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(IBUF(4))
      IBACK = IBACK + 2
      WRITE(NFDATA, 5605) IBUF(1),IBUF(2),IBUF(4),NOMFIC
      N1 = IBUF(4)
      IF ( N1 .EQ. 0 ) GO TO 3005
      JBACK = 0
      CALL LITAB(N1,NFDATA,'NOPO',JBACK)
      IBACK = IBACK + JBACK
      GO TO 3005
C
C    MOT CLEF 'FIN'
C    -------------
   32 IF ( .NOT. ISAUV ) THEN
         WRITE (IMPRIM,5615)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 32
         IF ( .NOT. ITEST ) GO TO 3006
      END IF
      CLOSE (NFDATA)
      RETURN
C
C    MOT CLEF 'LIRE'
C    --------------
   33 IF ( DETAIL ) WRITE (IMPRIM,5830)
      BACKSPACE NFDATA
      WRITE (IMPRIM,5835)
      CALL LIBENT(IMPRE)
      CALL LIBCAR(NOMFIC)
      NFIC = 39
      CALL TRUNIT (NFIC)
      CALL OUVRIR(NFIC,NOMFIC,'OLD',0,IOSTAT)
      IF (IOSTAT.NE.0) THEN
         WRITE(IMPRIM,9000)
         GO TO 3000
      END IF
      NBLIGN = 0
  332 CONTINUE
      READ(NFIC,*,END=333)
      NBLIGN = NBLIGN + 1
      GO TO 332
  333 CONTINUE
      REWIND (NFIC)
      IF (NBLIGN .EQ. 0) THEN
         WRITE(IMPRIM,5838)
         GO TO 3000
      END IF
      WRITE(IMPRIM,5836) NBLIGN
      IF (IMPRE .NE. 0) THEN
         IF (DETAIL) WRITE(IMPRIM,5831)
         WRITE(IMPRIM,5837)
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
  331 CONTINUE
      WRITE (IMPRIM,5840)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 331
      IF ( .NOT. ITEST ) GO TO 3000
      IF ( DETAIL ) WRITE (IMPRIM,5845)
  337 CONTINUE
      WRITE (IMPRIM,5850)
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
      IBACK = NL2-NL1+1
      GO TO 3005
C
C    MOT CLEF 'CONT'
C    --------------
   34 IF ( DETAIL ) WRITE (IMPRIM,5855)
      WRITE (IMPRIM,5860)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 34
      ICONT = .NOT. ITEST
      BACKSPACE NFDATA
      GO TO 3000
C
C   MOT CLE 'INTR'
C   --------------
   35 CONTINUE
      IF ( DETAIL ) WRITE (IMPRIM,5890)
      WRITE (IMPRIM,5895)
      CALL LIBENT(IMPRE)
      CALL LIBCAR(NOMFIC)
      CALL LIBENT(IBUF(2))
      WRITE(NFDATA,6900) IMPRE,IBUF(2),NOMFIC
      IBACK = IBACK + 3
      IINTR = .TRUE.
      GO TO 3005
C
C    MOT CLE 'TUER'
C    -------------
   36 IF ( DETAIL ) WRITE(IMPRIM,5865)
      WRITE(IMPRIM,5870)
      CALL LECTU2(1,IMPRE,IBUF(1))
      IF ( IBUF(1) .NE. 0 ) GO TO 361
      BACKSPACE NFDATA
      GO TO 3000
  361 WRITE(NFDATA,6875) IMPRE,IBUF(1)
      IBACK = IBACK + 1
      DO 362 J=1,IBUF(1)
         WRITE(IMPRIM,5880) J
         CALL LIBENT(IBUF(2))
         WRITE(NFDATA,6885) IBUF(2)
         IBACK = IBACK + 1
  362 CONTINUE
      GO TO 3005
C
C    MOT CLE 'IMPR'
C    -------------
   37 IF ( DETAIL ) WRITE(IMPRIM,5900)
      WRITE(IMPRIM,5905)
      CALL LECTU2(1,IBUF(1),IBUF(2))
      WRITE(NFDATA,6910) IBUF(1),IBUF(2)
      GO TO 3005
C
C    MOT CLE 'DESS'
C    -------------
   40 IF ( DETAIL ) WRITE (IMPRIM,5596)
      WRITE (IMPRIM,99) ' --  ITERM1 ITERM2 IOPT NINOPO ?'
      CALL LECTU4(1,ITERM1,ITERM2,IOPT,NINOPO)
      IBACK = IBACK + 1
      WRITE (NFDATA,'(4I6,T41,A)') ITERM1,ITERM2,IOPT,NINOPO,
     +         '$ ITERM1 ITERM2 IOPT NINOPO'
      GO TO 3005
C
C    MOT CLE 'EXTR'
C    -------------
   41 IF ( DETAIL ) WRITE (IMPRIM,5597)
        WRITE (IMPRIM,99) ' --  NINOPE NINOPS NBREF ?'
        CALL LIBENT(NINOPE)
        CALL LIBENT(NINOPS)
        CALL LIBENT(NBREF)
        WRITE (NFDATA,'(3I6,T41,A)') NINOPE,NINOPS,NBREF,
     +                    '$ NINOPE NINOPS NBREF ?'
        DO 3333 JJ = 1 , NBREF
           WRITE(IMPRIM,5598) JJ
           CALL LIBENT(NREF)
           WRITE (NFDATA,'(I6,T41,A)') NREF,
     +                    '$ REFERENCE ?'
 3333   CONTINUE
        IBACK = IBACK + 1 + NREF
        GO TO 3005
C
C    MOT CLE 'MENU' OU '?   ' OU MOT CLE INCONNU
C    -------------------------------------------
   38 IF ( ILIST .EQ. 3  .AND.  NOMCLE .GE. 8 ) BACKSPACE NFDATA
      CALL IMMEN3(DETAIL)
      GO TO 3000
C
C    ANNULATION EVENTUELLE DU PARAGRAPHE PRECEDENT
C    ---------------------------------------------
 3005 WRITE (IMPRIM,5630)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 3005
      IF ( .NOT. ITEST ) GO TO 3000
 3006 CONTINUE
      DO 3007 J1 = 1,IBACK
 3007 BACKSPACE NFDATA
      GO TO 3000
C
C  99 FORMAT(A)                                                         #GB
C5001 FORMAT(' --  KEYWORD ? ')                                         #GB
C5000 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION FOR APNOP3'       #GB
C    +,/,79('*'))                                                       #GB
C5002 FORMAT(' **  WRITE IN CAPITALS PLEASE '/)                         #GB
C5005 FORMAT('''',17A4,'''')                                            #GB
C5006 FORMAT('''',A,'''')                                               #GB
C5040 FORMAT(' --  NAME OF DATA FILE TO CREATE (A) ? ')                 #GB
C5050 FORMAT(' %% KEYWORD UNKNOWN ')                                    #GB
C5150 FORMAT(' %%  FIRST USE KEYWORD ',A,' PLEASE')                     #GB
C5166 FORMAT(' %% THE SUBDOMAIN NUMBER MUST BE STRICTLY POSITIVE',      #GB
C    +/' RE-ENTER ITS VALUE NUDSD ?')                                   #GB
C5246 FORMAT(' PRINT PARAMETER                             (I)  IMPRE'/ #GB
C    +       ' LEVEL NUMBER OF THE RESULTING MESH          (I)  NIVEAU'/#GB
C    + ' TETRAHEDRON (5), PENTAHEDRON (6), HEXAHEDRON (7)  (I)  NCGE'/  #GB
C    +       ' ** IT CORRESPONDS TO A UNIT ELEMENT !'/                  #GB
C    +       ' NO REFERENCE (0) OR REFERENCE (1)           (I)  IREF')  #GB
C5247 FORMAT(' --  IMPRE NIVEAU NCGE IREF ?')                           #GB
C5248 FORMAT(4I6,T41,'$ IMPRE NIVEAU NCGE IREF')                        #GB
C5270 FORMAT(' PRINT PARAMETER                             (I)  IMPRE'/ #GB
C    +       ' LEVEL OF THE INITIAL MESH                   (I)  NIVEA1'/#GB
C    +       ' LEVEL OF THE RESULTING MESH                 (I)  NIVEA2')#GB
C7000 FORMAT(' PRINT PARAMETER                             (I)  IMPRE'/ #GB
C    +       ' LEVEL OF THE INITIAL MESH                   (I)  NIVEA1'/#GB
C    +       ' LEVEL OF THE RESULTING MESH                 (I)  NIVEA2'/#GB
C    +       ' MAXIMUM NUMBER OF ELEMENTS BY COLOUR        (I)  LVECT'/ #GB
C    +       ' NAME OF THE ASSOCIATED ARRAY                (A)  NOMCOU'/#GB
C    +       ' NUMBER OF CURVED SURFACES                   (I)  NLC')   #GB
C5271 FORMAT(' SPLITTING PARAMETER FOR EACH ELEMENT        (I)  N')     #GB
C5272 FORMAT(' INPUT FUNCTION F2D3D (YES-NO) ?')                        #GB
C5273 FORMAT(' ** INPUT SUBROUTINE F2D3D AT EXECUTION')                 #GB
C5275 FORMAT(' --  IMPRE NIVEA1 NIVEA2 ?')                              #GB
C5276 FORMAT(' --  IMPRE NIVEA1 NIVEA2 N ?')                            #GB
C5280 FORMAT(3I6,T41,'$ IMPRE NIVEA1 NIVEA2 ')                          #GB
C5281 FORMAT(4I6,T41,'$ IMPRE NIVEA1 NIVEA2 N ')                        #GB
C5282 FORMAT(I6,T41,'$ INTERPRETATION SI 1')                            #GB
C5460 FORMAT(' PRINT PARAMETER                             (I)  IMPRE'/ #GB
C    +       ' LEVEL OF INITIAL MESH                       (I)  NIVEA1'/#GB
C    +       ' LEVEL OF RESULTING MESH                     (I)  NIVEA2'/#GB
C    +' NUMBER OF NODES ON EACH EDGE (WITHOUT EXTREMITIES) (I)  N1'/    #GB
C    +' NUMBER OF INTERNAL NODES ON EACH TRIANGULAR FACE   (I)  ISET'/  #GB
C    +'                        ON EACH QUADRILATERAL FACE  (I)  ISEQ'/  #GB
C    +'                        ON EACH TETRAHEDRON         (I)  ISETE'/ #GB
C    +'                        ON EACH PENTAHEDRON         (I)  ISEPE'/ #GB
C    +'                        ON EACH HEXAHEDRON          (I)  ISEHE'/ #GB
C    +' NOESOM = 1 THE VERTICES AND NODES COINCIDE         (I)  NOESOM' #GB
C    +/'          0 THE VERTICES AND NODES DO NOT COINCIDE')            #GB
C5465 FORMAT(' --  IMPRE NIVEA1 NIVEA2 N1 ISE(T Q TE PE HE) NOESOM ?')  #GB
C5470 FORMAT(6I6,T41,'$ IMPRE NIVEA1 NIVEA2 N1 ISET ISEQ'/              #GB
C    +       4I6,T41,'$ ISETE ISEPE ISEHE NOESOM')                      #GB
C5595 FORMAT(' PRINT PARAMETER OF THE D.S.  ( 0 10 )       (I)  IMPRE', #GB
C    +     /,' LEVEL OF THE RESULTING FILE                 (I)  NINOPO',#GB
C    +   /,' NAME OF THE RESULTING FILE                  (A)  NOM NOPO',#GB
C    +    /,' NUMBER OF ARRAYS ASSOCIATED TO THIS D.S.    (I)  NTNOPO') #GB
C5596 FORMAT(' ''GRAPHIC'' PERIPHERAL ( PARAMETRE 1 )     (I)  ITERM1'  #GB
C    +     /' DITTO ( PARAMETRE 2 )                       (I)  ITERM2'/ #GB
C    +      ' PLOTTING OPTION ( 1 A 4 )                   (I)  IOPT '/  #GB
C    +      ' LEVEL OF THE D.S. TO PLOT                   (I)  NINOPO'/ #GB
C    +      ' **  THE D.S. IS IN MAIN MEMORY ')                         #GB
C5597 FORMAT( ' LEVEL OF THE INITIAL MESH                 (I)  NINOPE'/ #GB
C    +        ' LEVEL OF THE RESULTING MESH               (I)  NINOPS'/ #GB
C    +        ' NUMBER OF REFERENCE NUMBERS TO EXTRACT    (I)  NBREF '/)#GB
C5598 FORMAT('  REFERENCE NUMBER ',I3)                                  #GB
C5600 FORMAT(' --  IMPRE NINOPO NOM_NOPO NTNOPO ?')                     #GB
C5605 FORMAT(3I6,T41,'$ IMPRE NINOPO NTNOPO'/1X,A,/,'$ FILE NAME'       #GB
C    +)                                                                 #GB
C5615 FORMAT(' --  EXIT WITHOUT CALLING ''SAUV'' (YES-NO) ?')           #GB
C5630 FORMAT(' --  DELETE THIS PARAGRAPH (YES-NO) ?')                   #GB
C5685 FORMAT(' --  HELP (YES-NO) ?')                                    #GB
C5711 FORMAT(' --  %%  RE-ENTER THIS VALUE PLEASE   (I)  !')            #GB
C5725 FORMAT(' %%  THE NUMBER OF POINT',I3,' MUST BE > 0 OU <= ',I3)    #GB
C5826 FORMAT(' **  SOME SUGGESTIONS (YES-NO) ?')                        #GB
C5830 FORMAT(' PRINT PARAMETER                    (I)  IMPRE',/,        #GB
C    +       ' INPUT FILENAME                     (A)  NOMFIC')         #GB
C5831 FORMAT(' NUMBER OF THE FIRST LINE TO READ   (I)  LIGNE1',/,       #GB
C    +       ' NUMBER OF THE LAST LINE TO READ    (I)  LIGNE2')         #GB
C5835 FORMAT(' --  IMPRE NOMFIC ?')                                     #GB
C5836 FORMAT(' THE FILE CONTAINS ',I6,' LINES')                         #GB
C5837 FORMAT(' --  LIGNE1 LIGNE2 ?')                                    #GB
C5838 FORMAT(' %% THE FILE IS EMPTY')                                   #GB
C5840 FORMAT(' -- CARRY OVER CERTAIN LINES (YES-NO) ?')                 #GB
C5845 FORMAT(' PRINT PARAMETER                        (I)  IMPRE',/,    #GB
C    +       ' NUMBER OF THE FIRST LINE TO CARRY OVER (I)  LIGNE1',/,   #GB
C    +       ' NUMBER OF THE LAST LINE TO CARRY OVER  (I)  LIGNE2')     #GB
C5850 FORMAT(' --  IMPRE LIGNE1 LIGNE2 ?')                              #GB
C5855 FORMAT(' **  THE CONTROLS TEST THE COMPATIBILITY OF YOUR DATA     #GB
C    +',/,   '     ( VALUES - ORER - .... ETC ) ')                      #GB
C5860 FORMAT(' -- DELETE TEH CONTROLES (YES-NO) ?')                     #GB
C5865 FORMAT(' PRINT PARAMETER                             (I)  IMPRE', #GB
C    +     /,' NUMBER OF NOPO STRUCTURES IN MAIN MEMORY    (I)  NBRE',/,#GB
C    +       ' ** FOR EACH ONE ITS LEVEL                   (I)  NINOPO')#GB
C5870 FORMAT(' -- IMPRE NBRE ?')                                        #GB
C5880 FORMAT(' -- NIVEAU(',I3,') ?')                                    #GB
C6875 FORMAT(2I6,T41,'$ IMPRE NUMBER OF DS NOPO IM MM TO DELETE')       #GB
C6885 FORMAT(I6,T41,'$ NIVEAU')                                         #GB
C5890 FORMAT(' PRINT PARAMETER                            (I)  IMPRE',/ #GB
C    +,   ' FILE NAME OF THE D.S. NOPO                 (A)  NOM NOPO',/ #GB
C    +,      ' LEVEL OF THIS D.S.                         (I)  NINOPO',/#GB
C    +,      ' **  NINOPO IS EVIDENTLY A VALUE NOT YET IN USE')         #GB
C5895 FORMAT(' --  IMPRE NOM_NOPO NINOPO ?')                            #GB
C6900 FORMAT(2I6,T41,'$ IMPRE NINOPO ( EXTERNAL D.S. )'/1X,A,/,         #GB
C    +'$ FILE NAME')                                                    #GB
C5900 FORMAT(' PRINT PARAMETER                            (I)  IMPRE',/ #GB
C    +,      ' LEVEL OF THIS D.S.                         (I)  NINOPO',/#GB
C    +,      ' ** THE DS IS EVIDENTLY IN MAIN MEMORY')                  #GB
C5905 FORMAT(' --  IMPRE NINOPO ?')                                     #GB
C6910 FORMAT(2I6,T41,'$ IMPRE NINOPO ')                                 #GB
C9000 FORMAT(' %% ERROR CNVAP3 : INCORRECT FILE OPENING')               #GB
C
   99 FORMAT(A)                                                         #F
 5001 FORMAT(' --  MOT CLEF ? ')                                        #F
 5000 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE APNOP#F
     +3',/,79('*'))                                                     #F
 5002 FORMAT(' **  ECRIRE EN MAJUSCULES S.V.P. '/)                      #F
 5005 FORMAT('''',17A4,'''')                                            #F
 5006 FORMAT('''',A,'''')                                               #F
 5040 FORMAT(' --  NOM DU FICHIER DE DONNEES A CREER (A) ? ')           #F
 5050 FORMAT(' %% MOT CLE INCONNU ')                                    #F
 5150 FORMAT(' %%  PASSER PAR LE MOT CLEF ',A,' AVANT S.V.P.')          #F
 5166 FORMAT(' %% LE NUMERO DE SOUS-DOMAINE DOIT ETRE STRICTEMENT',     #F
     +' POSITIF'/' REDONNER SA VALEUR NUDSD ?')                         #F
 5246 FORMAT(' PARAMETRE D''IMPRESSION                      (I)  IMPRE'/#F
     +       ' NUMERO DE NIVEAU DU MAILLAGE RESULTAT       (I)  NIVEAU'/#F
     +       ' TETRAEDRE (5), PENTAEDRE (6), HEXAEDRE (7)  (I)  NCGE'/  #F
     +       ' ** IL S''AGIT DE L''ELEMENT UNITE !'/                    #F
     +       ' PAS DE REFERENCE (0) OU REFERENCE (1)       (I)  IREF')  #F
 5247 FORMAT(' --  IMPRE NIVEAU NCGE IREF ?')                           #F
 5248 FORMAT(4I6,T41,'$ IMPRE NIVEAU NCGE IREF')                        #F
 5270 FORMAT(' PARAMETRE D'' IMPRESSION                    (I)  IMPRE'/ #F
     +       ' NIVEAU DU MAILLAGE INITIAL                 (I)  NIVEA1'/ #F
     +       ' NIVEAU DU MAILLAGE RESULTAT                (I)  NIVEA2') #F
 7000 FORMAT(' PARAMETRE D'' IMPRESSION                    (I)  IMPRE'/ #F
     +       ' NIVEAU DU MAILLAGE INITIAL                 (I)  NIVEA1'/ #F
     +       ' NIVEAU DU MAILLAGE RESULTAT                (I)  NIVEA2'/ #F
     +       ' NOMBRE MAXIMUM D''ELEMENTS PAR COULEUR      (I)  LVECT'/ #F
     +       ' NOM DU TABLEAU ASSOCIE                     (A)  NOMCOU'/ #F
     +       ' NOMBRE DE SURFACES COURBES                 (I)  NLC')    #F
 5271 FORMAT(' PARAMETRE DE SUBDIVISION DE CHAQUE ELEMENT (I)  N')      #F
 5272 FORMAT(' DONNER LA FONCTION F2D3D EN INTERPRETEE (OUI-NON) ?')    #F
 5273 FORMAT(' ** FOURNIR LA SUBROUTINE F2D3D A L''EXECUTION')          #F
 5275 FORMAT(' --  IMPRE NIVEA1 NIVEA2 ?')                              #F
 5276 FORMAT(' --  IMPRE NIVEA1 NIVEA2 N ?')                            #F
 5280 FORMAT(3I6,T41,'$ IMPRE NIVEA1 NIVEA2 ')                          #F
 5281 FORMAT(4I6,T41,'$ IMPRE NIVEA1 NIVEA2 N ')                        #F
 5282 FORMAT(I6,T41,'$ INTERPRETATION SI 1')                            #F
 5460 FORMAT(' PARAMETRE D'' IMPRESSION                    (I)  IMPRE'/ #F
     +       ' NIVEAU DU MAILLAGE INITIAL                 (I)  NIVEA1'/ #F
     +       ' NIVEAU DU MAILLAGE RESULTAT                (I)  NIVEA2'/ #F
     +' NOMBRE DE NOEUDS SUR CHAQUE ARETE (HORS EXTREMITES) (I)  N1'/   #F
     +' NOMBRE DE NOEUDS INTERNES A CHAQUE FACE TRIANGULAIRE(I)  ISET'/ #F
     +'                        A CHAQUE FACE QUADRANGULAIRE (I)  ISEQ'/ #F
     +'                        A CHAQUE TETRAEDRE           (I)  ISETE'/#F
     +'                        A CHAQUE PENTAEDRE           (I)  ISEPE'/#F
     +'                        A CHAQUE HEXAEDRE            (I)  ISEHE'/#F
     +' NOESOM = 1 LES SOMMETS SONT DES NOEUDS              (I)  NOESOM'#F
     +/'          0 LES SOMMETS NE SONT PAS DES NOEUDS')                #F
 5465 FORMAT(' --  IMPRE NIVEA1 NIVEA2 N1 ISE(T Q TE PE HE) NOESOM ?')  #F
 5470 FORMAT(6I6,T41,'$ IMPRE NIVEA1 NIVEA2 N1 ISET ISEQ'/              #F
     +       4I6,T41,'$ ISETE ISEPE ISEHE NOESOM')                      #F
 5595 FORMAT(' PARAMETRE D''IMPRESSION DE LA S.D.  ( 0 10 ) (I)  IMPRE',#F
     +     /,' NIVEAU DU FICHIER RESULTAT                  (I)  NINOPO',#F
     +   /,' NOM DU FICHIER RESULTAT                     (A)  NOM NOPO',#F
     +     /,' NOMBRE DE TABLEAUX ASSOCIES A CETTE S.D.    (I)  NTNOPO')#F
 5596 FORMAT(' PERIFERIQUE ''GRAPHIQUE'' ( PARAMETRE 1 )    (I)  ITERM1'#F
     +     /' IDEM ( PARAMETRE 2 )                        (I)  ITERM2'/ #F
     +      ' OPTION DE TRACE ( 1 A 4 )                   (I)  IOPT '/  #F
     +      ' NIVEAU DE LA S.D. A DESSINER                (I)  NINOPO'/ #F
     +      ' **  LA S.D. EST EN MEMOIRE CENTRALE ')                    #F
 5597 FORMAT( ' NIVEAU DU MAILLAGE INITIAL                 (I)  NINOPE'/#F
     +        ' NIVEAU DU MAILLAGE RESULTAT                (I)  NINOPS'/#F
     +       ' NOMBRE DE NUMEROS DE REFERENCE A EXTRAIRE  (I)  NBREF '/)#F
 5598 FORMAT('  REFERENCE NUMERO ',I3)                                  #F
 5600 FORMAT(' --  IMPRE NINOPO NOM_NOPO NTNOPO ?')                     #F
 5605 FORMAT(3I6,T41,'$ IMPRE NINOPO NTNOPO'/1X,A,/,'$ NOM DU FICHIER'  #F
     +)                                                                 #F
 5615 FORMAT(' --  SORTIR SANS APPELER ''SAUV'' (OUI-NON) ?')           #F
 5630 FORMAT(' --  ANNULER CE PARAGRAPHE (OUI-NON) ?')                  #F
 5685 FORMAT(' --  DES DETAILS (OUI-NON) ?')                            #F
 5711 FORMAT(' --  %%  REDONNER CETTE VALEUR S.V.P.   (I)  !')          #F
 5725 FORMAT(' %%  LE NUMERO DU POINT',I3,' DOIT ETRE > 0 OU <= ',I3)   #F
 5826 FORMAT(' **  QUELQUES CONSEILS (OUI-NON) ?')                      #F
 5830 FORMAT(' PARAMETRE D'' IMPRESSION            (I)  IMPRE',/,       #F
     +       ' NOM DU FICHIER A LIRE              (A)  NOMFIC')         #F
 5831 FORMAT(' NUMERO DE LA PREMIERE LIGNE A LIRE (I)  LIGNE1',/,       #F
     +       ' NUMERO DE LA DERNIERE LIGNE A LIRE (I)  LIGNE2')         #F
 5835 FORMAT(' --  IMPRE NOMFIC ?')                                     #F
 5836 FORMAT(' LE FICHIER CONTIENT ',I6,' LIGNES')                      #F
 5837 FORMAT(' --  LIGNE1 LIGNE2 ?')                                    #F
 5838 FORMAT(' %% LE FICHIER EST VIDE')                                 #F
 5840 FORMAT(' -- REPORTER CERTAINES DE CES LIGNES (OUI-NON) ?')        #F
 5845 FORMAT(' PARAMETRE D'' IMPRESSION                (I)  IMPRE',/,   #F
     +       ' NUMERO DE LA PREMIERE LIGNE A REPORTER (I)  LIGNE1',/,   #F
     +       ' NUMERO DE LA DERNIERE LIGNE A REPORTER (I)  LIGNE2')     #F
 5850 FORMAT(' --  IMPRE LIGNE1 LIGNE2 ?')                              #F
 5855 FORMAT(' **  LES CONTROLES TESTENT LA COMPATIBILITE DE VOS DONNEES#F
     +',/,   '     ( VALEURS - ORDRE - .... ETC ) ')                    #F
 5860 FORMAT(' -- SUPPRIMER LES CONTROLES (OUI-NON) ?')                 #F
 5865 FORMAT(' PARAMETRE D'' IMPRESSION                     (I)  IMPRE',#F
     +     /,' NOMBRE DE STRUCTURES NOPO A TUER EN M.C.    (I)  NBRE',/,#F
     +       ' ** POUR CHACUNE SON NIVEAU                  (I)  NINOPO')#F
 5870 FORMAT(' -- IMPRE NBRE ?')                                        #F
 5880 FORMAT(' -- NIVEAU(',I3,') ?')                                    #F
 6875 FORMAT(2I6,T41,'$ IMPRE  NOMBRE DE SD NOPO EN MC A TUER')         #F
 6885 FORMAT(I6,T41,'$ NIVEAU')                                         #F
 5890 FORMAT(' PARAMETRE D'' IMPRESSION                    (I)  IMPRE',/#F
     +,    ' NOM DU FICHIER DE LA S.D. NOPO             (A)  NOM NOPO',/#F
     +,      ' NIVEAU DE CETTE S.D.                       (I)  NINOPO',/#F
     +,      ' **  NINOPO EST EVIDEMMENT UNE VALEUR NON DEJA EMPLOYEE') #F
 5895 FORMAT(' --  IMPRE NOM_NOPO NINOPO ?')                            #F
 6900 FORMAT(2I6,T41,'$ IMPRE NINOPO ( SD EXTERIEURE )'/1X,A,/,         #F
     +'$ NOM DU FICHIER')                                               #F
 5900 FORMAT(' PARAMETRE D'' IMPRESSION                    (I)  IMPRE',/#F
     +,      ' NIVEAU DE CETTE S.D.                       (I)  NINOPO',/#F
     +,      ' **  LA SD EST EVIDEMMENT EN MEMOIRE CENTRALE')           #F
 5905 FORMAT(' --  IMPRE NINOPO ?')                                     #F
 6910 FORMAT(2I6,T41,'$ IMPRE NINOPO ')                                 #F
 9000 FORMAT(' %% ERREUR CNVAP3 : MAUVAISE OUVERTURE DE FICHIER')       #F
C
      END
          
