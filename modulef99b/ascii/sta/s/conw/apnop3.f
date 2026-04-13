      SUBROUTINE APNOP3(M,XM,XYZ23,XYZ33,F2D3D)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ** SOUS-PROGRAMME MIS DANS CONW CAR APPEL DE MA23DW
C  BUT : APPELLE A L' AIDE DE CARTES DONNEES TOUS LES MODULES
C  ---   POUR MODIFIER ( ET GENERER DANS DES CAS SIMPLES ) UNE S.D. NOPO
C        3D
C  PARAMETRES D ENTREE :
C  ---------------------
C  M,XM      : SUPER-TABLEAU DE TRAVAIL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE  INRIA 1985
C  .....................................................................
      PARAMETER (LMTCL1=1,LMTCL2=5,LMTCL3=14,LMTCL4=8,NREFMA=100)
      CHARACTER*4 MTCL1(LMTCL1),MTCL2(LMTCL2),MTCL3(LMTCL3),
     +   MTCL4(LMTCL4)
      INTEGER REF(NREFMA)
      CHARACTER*68 TEXTE,NOMFIC*72,BUFF*4,NOMCOU*4
      LOGICAL DETAIL,FONINT
      DIMENSION M(*),XM(*),ITYP(1),NB(4),TRANS(12),NNFRON(2)
      EXTERNAL FFRONT,XYZ23,XYZ33,F2D3D
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDAT(2),NOMCRE(6),LONREE,IMPRE,IMPLEC,
     +              IFILL(2)
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,N1020(1020)
      COMMON /ALNOPO/NZNOPO(19)
      DATA MTCL1/'POIN'/
      DATA MTCL2/'INTR','MANU','OBJE','MA23','SU23'/
      DATA MTCL3/'TRAN','ROTA','SYMD','SYMP','DILA','RECO','Q4T ',
     +           'TETR','RETR','ADPO','RENC','RENE','NUME','COUL'/
      DATA MTCL4/'SAUV','INTR','TUER','IMPR','DESS','EXTR','FIN '
     +           ,'F   '/
C
      IMPRIM = IINFO('IMPRIMANTE')
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,1000) NTITRE
      NFNUL = 0
      NCONT2 = 0
      NCONT3 = 0
C     NFNOPO = 10
C
C    LECTURE DU MOT CLE ET RECONNAISSANCE DE SON INDICE DE TRAITEMENT
C    ----------------------------------------------------------------
 2000 CALL LIBMAJ(TEXTE)
      NB(1) = LMTCL1
      NB(2) = LMTCL2
      NB(3) = LMTCL3
      NB(4) = LMTCL4
      DO 501 J=1,4
         DO 501 I=1,NB(J)
            NOMCLE = I
            ILIST  = J
            IF      (J .EQ. 1) THEN
               IF (TEXTE(1:4) .EQ. MTCL1(I)) GO TO 502
            ELSE IF (J .EQ. 2) THEN
               IF (TEXTE(1:4) .EQ. MTCL2(I)) GO TO 502
            ELSE IF (J .EQ. 3) THEN
               IF (TEXTE(1:4) .EQ. MTCL3(I)) GO TO 502
            ELSE IF (J .EQ. 4) THEN
               IF (TEXTE(1:4) .EQ. MTCL4(I)) GO TO 502
            END IF
  501 CONTINUE
      WRITE (IMPRIM,1002) TEXTE(1:4)
      STOP
C
C    NOMCLE = NUMERO DU TRAITEMENT A EFFECTUER ( LISTE ILIST )
C    ---------------------------------------------------------
  502 CONTINUE
      IF ( ILIST .NE. 4  .OR.  NOMCLE .LT. 5 ) THEN
         IF ( ILIST .EQ. 2  .AND. NOMCLE .EQ. 4 ) THEN
            IMPRE = 1
         ELSE
            CALL LIBENT(IMPRE)
         END IF
      END IF
      IF ( IMPRE .GT. 1 ) IMPRE = IMPRE - 1
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,1001) TEXTE
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,1003) TEXTE(1:4)
      IF ( ILIST .EQ. 1 ) THEN
         GO TO 11
      ELSE IF ( ILIST .EQ. 2 ) THEN
         GO TO (42,22,23,24,25),NOMCLE
      ELSE IF ( ILIST .EQ. 3 ) THEN
         GO TO (31,31,31,31,31,31,32,33,34,35,36,36,31,37),NOMCLE
      ELSE IF ( ILIST .EQ. 4 ) THEN
         GO TO (41,42,43,44,45,47,46,46),NOMCLE
      END IF
C     ------   'POIN'   --------------------------------------------
   11 CALL LIBENT(NPOINT)
      IELECT = 0
      IF ( NPOINT .LT. 0 ) THEN
         IELECT = 1
         NPOINT = - NPOINT
      END IF
C
C    ADRESSAGE                     REFERENCE DES POINTS     ----
C    ---------
      IANRPC = 0
      LNRPC  = NPOINT
      CALL READRE(1,':RPC',IANRPC,LNRPC,M,IRET)
C                                                COORDONNEES  --
      IACOOP = 0
      LCOOP  = 3 * NPOINT
      CALL READRE(2,':COO',IACOOP,LCOOP,M,IRET)
C                                                POINTEUR  -----
      IAPPOI = 0
      LPPOI  = NPOINT
      CALL READRE(1,':POI',IAPPOI,LPPOI,M,IRET)
      DO 121 I=1,LPPOI
         M(IAPPOI + I - 1) = 0
  121 CONTINUE
C
C    LECTURE DES NPOINT POINTS
C    -------------------------
      IERR = 0
      IAD = IACOOP
      IF ( IELECT .EQ. 0 ) THEN
C        ---   LECTURE DES POINTS SUR LE DATA   ---
         DO 122 I=1,NPOINT
            CALL LIBENT(I1)
            CALL LIBENT(M(IANRPC-1+I1))
            CALL LIBRSP(XM(IAD+3*I1-3))
            CALL LIBRSP(XM(IAD+3*I1-2))
            CALL LIBRSP(XM(IAD+3*I1-1))
            M(IAPPOI+I1-1) = I1
            IF ( I1 .GT. 0  .AND.  I1 .LE. NPOINT ) GO TO 122
            WRITE (IMPRIM,1004) I,I1
            IERR = 1
  122    CONTINUE
      ELSE
C        ---   DONNEES DES POINTS VIA LA SUBROUTINE SPDPTS   ---
         CALL SPDPTS(NPOINT,M(IAPPOI),M(IANRPC),XM(IACOOP))
      END IF
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,1006) NPOINT
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,1007) (I,M(IANRPC-1+I),
     +        XM(IAD+3*I-3),XM(IAD+3*I-2),XM(IAD+3*I-1),I=1,NPOINT)
      DO 124 I=1,NPOINT
         IF ( M(IAPPOI+I-1) ) 123,123,124
  123    IERR = 1
         WRITE (IMPRIM,1005) I
  124 CONTINUE
      IF ( IERR .GT. 0 ) STOP
      NCONT2 = 1
      CALL TUER(':POI',M)
      GO TO 2000
C     ------   'MANU'   --------------------------------------------
   22 IF ( NCONT2 .NE. 1 ) THEN
         WRITE (IMPRIM,1010)
         STOP
      END IF
      CALL LECTU2(1,NIVO1,NE)
      CALL TUERSD(M,'NOPO',NIVO1,1)
C
C    ADRESSAGES
C    ----------                      TYPE , S-D , NUMERO DES SOMMETS ---
      IANUM  = 0
      LNUM   = 10 * NE
      CALL READRE(1,':NUM',IANUM,LNUM,M,IRET)
C                                              REFERENCE DES SOMMETS ---
      IAREFS  = 0
      LREFS   = 8 * NE
      CALL READRE(1,':RES',IAREFS,LREFS,M,IRET)
C                                              REFERENCE DES ARETES  ---
      IAREFA  = 0
      LREFA   = 12 * NE
      CALL READRE(1,':REA',IAREFA,LREFA,M,IRET)
C                                              REFERENCE DES FACES   ---
      IAREFF  = 0
      LREFF   = 6 * NE
      CALL READRE(1,':REF',IAREFF,LREFF,M,IRET)
C
      I1 = IANUM
      I2 = IAREFS
      I3 = IAREFA
      I4 = IAREFF
      DO 222 I=1,NE
         CALL LIBENT(NTYP)
         LONGS = NBSOME(NTYP)
         LONGA = NBARET(NTYP)
         LONGF = NBFACE(NTYP)
         LONG  = LONGS + 1
         M( I1 ) = NTYP
         CALL LECTUT(1,M( I1 + 1 ),LONG)
         DO 221 J=1,LONGS
            NUM = M( I1 + J + 1 )
            M( I2 + J - 1 ) = M( IANRPC + NUM - 1 )
  221    CONTINUE
         IF ( LONGA .NE. 0 ) CALL LECTUT(1,M( I3 ) ,LONGA)
         IF ( LONGF .NE. 0 ) CALL LECTUT(1,M( I4 ) ,LONGF)
         I1 = I1 + LONG  + 1
         I2 = I2 + LONGS
         I3 = I3 + LONGA
         I4 = I4 + LONGF
  222 CONTINUE
C                                           COORDONNEES DES POINTS   ---
      IACORA  = 0
      LCORA   = 24 * NE
      CALL READRE(2,':COP',IACORA,LCORA,M,IRET)
C                                           NUMEROS COMPRESSES       ---
      IANUC  = 0
      LNUMC   = 8 * NE
      CALL READRE(1,':NUC',IANUC,LNUMC,M,IRET)
C
      CALL RENUS(M(IANUM),NE,M(IANUC),NP,M(IANUM))
C
      I2 = IACORA
      DO 223 J=1,NP
         I1 = IACOOP + 3 * ( M( IANUC + J - 1 ) - 1 )
         CALL TRTATA(M(I1),M(I2),3)
         I2 = I2 + 3
  223 CONTINUE
      CALL TUER(':NUC',M)
C
      NDIM = 3
      CALL CONOPO(M,M,NDIM,NE,NP,IANUM,IAREFS,IAREFA,IAREFF,IACORA,
     +            NFNUL,NIVO1)
      CALL TUER(':NUM',M)
      CALL TUER(':RES',M)
      CALL TUER(':REA',M)
      CALL TUER(':REF',M)
      CALL TUER(':COP',M)
      GO TO 2000
C     ------   'OBJE'   --------------------------------------------
   23 CALL LECTU3(1,NIVO1,NCGE,IREF) 
      NDIM = 3
      CALL MAOBJE(M,M,NCGE,NDIM,IREF,NFNUL,NIVO1)
      GO TO 2000
C     ------   'MA23'   --------------------------------------------
   24 CONTINUE
      ICALL = 2
      CALL MA23DW(M,M,ICALL,LECTEU,IBACK,XYZ23,XYZ33)
      GO TO 2000
C     ------   'SU23'   --------------------------------------------
   25 CONTINUE
      CALL LIBENT(NIVO1)
      CALL LIBENT(NIVO2)
      FONINT = .FALSE.
      CALL LIBENT(INTER)
      IF ( INTER .EQ. 1 ) THEN
         FONINT = .TRUE.
         IOPT = 1
         CALL F2D3IN(M,LECTEU,IOPT,IBACK)
      END IF
      NTRANS = 3
      CALL TN2D3D(M,NFNUL,NIVO1,NFNUL,NIVO2,NFNUL,FONINT,F2D3D,NTRANS)
      GO TO 2000
C    ------   'SYMD TRAN ROTA DILA RECO NUME'   --------------------
   31 CALL LECTU2(1,NIVO1,NIVO2)
      IF ( NOMCLE .EQ. 6 ) THEN
         CALL LIBENT(NIVO3)
         CALL LIBRSP(EPS)
         CALL LIBENT(IOPT)
      END IF
      CALL LECTU2(1,NBNNF,NBNNSD)
      IF ( NBNNF .LE. 0 ) GO TO 312
C                                            NUMERO  FRONTIERE --
      IANNF  = 0
      LNNF   = 2 * NBNNF
      CALL READRE(1,'NNF ',IANNF ,LNNF,M,IRET)
      IADR = IANNF
      DO 311 I =1,NBNNF
         CALL LECTU2(1,M(IADR),M(IADR+1))
         IADR = IADR + 2
  311 CONTINUE
C                                                  NUMERO S.D --
  312 CONTINUE
      IF ( NBNNSD .LE. 0 ) GO TO 314
      IANNSD = 0
      LNDSD  = 2 * NBNNSD
      CALL READRE(1,'NNSD',IANNSD,LNDSD,M,IRET)
      IADR = IANNSD
      DO 313 I =1,NBNNSD
         CALL LECTU2(1,M(IADR),M(IADR+1))
         IADR = IADR + 2
  313 CONTINUE
C
  314 CONTINUE
      IF ( NOMCLE .EQ. 13 ) THEN
C     ------   'NUME'   --------------------------------------------
         IF ( NBNNF .EQ. 0 .AND.  NBNNSD .EQ. 0 ) GO TO 315
         ITYP(1) = 0
         INVER = 0
         CALL MODNOP(M,NFNUL,NIVO1,NFNUL,NIVO2,1,ITYP(1),TRANS,INVER,
     +               NBNNF,M(IANNF),NBNNSD,M(IANNSD))
         GO TO 315
         ENDIF
      IF ( NOMCLE .EQ. 1 ) THEN
C     ------   'TRAN'   --------------------------------------------
         ITYP(1) = 1
         CALL AZEROR(12,1,1,TRANS)
         CALL LIBRSP(TRANS(1))
         CALL LIBRSP(TRANS(2))
         CALL LIBRSP(TRANS(3))
         CALL MODNOP(M,NFNUL,NIVO1,NFNUL,NIVO2,1,ITYP(1),TRANS,0,
     +               NBNNF,M(IANNF),NBNNSD,M(IANNSD))
      END IF
      IF ( NOMCLE .EQ. 2 ) THEN
C     ------   'ROTA'   --------------------------------------------
         ITYP(1) = 3
         CALL AZEROR(12,1,1,TRANS)
         CALL LIBRSP(TRANS(1))
         CALL LIBRSP(TRANS(2))
         CALL LIBRSP(TRANS(3))
         CALL LIBRSP(TRANS(7))
         CALL LIBRSP(TRANS(4))
         CALL LIBRSP(TRANS(5))
         CALL LIBRSP(TRANS(6))
         CALL MODNOP(M,NFNUL,NIVO1,NFNUL,NIVO2,1,ITYP(1),TRANS,0,
     +               NBNNF,M(IANNF),NBNNSD,M(IANNSD))
      END IF
      IF ( NOMCLE .EQ. 3  .OR.  NOMCLE .EQ. 4 ) THEN
C     ------   'SYMP'   --------------------------------------------
         ITYP(1) = 2
         CALL AZEROR(12,1,1,TRANS)
         CALL LIBRSP(TRANS(1))
         CALL LIBRSP(TRANS(2))
         CALL LIBRSP(TRANS(3))
         CALL LIBRSP(TRANS(4))
         CALL MODNOP(M,NFNUL,NIVO1,NFNUL,NIVO2,1,ITYP(1),TRANS,1,
     +               NBNNF,M(IANNF),NBNNSD,M(IANNSD))
      END IF
      IF ( NOMCLE .EQ. 5 ) THEN
C     ------   'DILA'   --------------------------------------------
         ITYP(1) = 4
         CALL AZEROR(12,1,1,TRANS)
         CALL LIBRSP(TRANS(1))
         CALL LIBRSP(TRANS(2))
         CALL LIBRSP(TRANS(3))
         CALL LIBRSP(TRANS(4))
         CALL LIBRSP(TRANS(5))
         CALL LIBRSP(TRANS(6))
         CALL MODNOP(M,NFNUL,NIVO1,NFNUL,NIVO2,1,ITYP(1),TRANS,0,
     +               NBNNF,M(IANNF),NBNNSD,M(IANNSD))
      END IF
      IF ( NOMCLE .EQ. 6 ) THEN
C     ------   'RECO'   --------------------------------------------
         NTAB = 0
         CALL RECOLC(M,M,EPS,NFNUL,NIVO1,NFNUL,NIVO2,IOPT,NTAB,NFNUL,
     +               NFNUL,NFNUL,NFNUL,NFNUL,NIVO3,NTAB,NFNUL,NFNUL,
     +               NTAB)
         NIVO4 = NIVO3
         IF ( NBNNF .EQ. 0 .AND.  NBNNSD .EQ. 0 ) GO TO 317
         ITYP(1) = 0
         INVER = 0
         CALL MODNOP(M,NFNUL,NIVO3,NFNUL,NIVO4,1,ITYP(1),TRANS,INVER,
     +               NBNNF,M(IANNF),NBNNSD,M(IANNSD))
  317    CONTINUE
      END IF
  315 CONTINUE
      IF ( NBNNF .GT. 0 )  CALL TUER('NNF ',M)
      IF ( NBNNSD .GT. 0 ) CALL TUER('NNSD',M)
      GO TO 2000
C     ------   'Q4T '   --------------------------------------------
   32 CALL LECTU2(1,NIVO1,NIVO2)
      CALL QUA4TR(M,M,NFNUL,NIVO1,NFNUL,NIVO2)
      GO TO 2000
C     ------   'TETR'   --------------------------------------------
   33 CALL LECTU2(1,NIVO1,NIVO2)
      IOPT = 0
      CALL DTRI3D(M,NFNUL,NIVO1,NFNUL,NIVO2,IOPT)
      GO TO 2000
C     ------   'RETR'   --------------------------------------------
   34 CALL LECTU3(1,NIVO1,NIVO2,N)
      NBFRON = 0
      FONINT = .FALSE.
      CALL RETRIN(M,NFNUL,NIVO1,NFNUL,NIVO2,NFNUL,N,NBFRON,NNFRON,
     +            FONINT,FFRONT)
      GO TO 2000
C     ------   'ADPO'   --------------------------------------------
   35 CALL LIBENT(NIVO1)
      CALL LIBENT(NIVO2)
      CALL LIBENT(N1)
      CALL LIBENT(ISET)
      CALL LIBENT(ISEQ)
      CALL LIBENT(ISETE)
      CALL LIBENT(ISEPE)
      CALL LIBENT(ISEHE)
      CALL LIBENT(NOESOM)
      CALL ADPNOP(M,N1,ISET,ISEQ,ISETE,ISEPE,ISEHE,NOESOM,NFNUL,NIVO1,
     +            NFNUL,NIVO2)
      GO TO 2000
C     ------   'RENC RENE'   ----------------------------------------
   36 CALL LECTU2(1,NIVO1,NIVO2)
      ICODE = 0
      IF ( NOMCLE .EQ. 12 ) ICODE = 1
      CALL GIBBS(M,ICODE,NFNUL,NIVO1,NFNUL,NIVO2,BUFF,LONG,IAD)
      CALL TUER(BUFF,M)
      GO TO 2000
C     ------   'COUL'   --------------------------------------------
   37 CALL LECTU2(1,NIVO1,NIVO2)
      CALL LIBENT(LVECT)
      CALL LIBENT(NLC)
      CALL LIBMAJ(NOMCOU)
      IACOL = 1
      IF ( NLC .NE. 0 ) THEN
         CALL READRE(1,':COL',IACOL,NLC,M,IRET)
         DO 371 J=1,NLC
            CALL LIBENT(M(IACOL+J-1))
  371    CONTINUE
      END IF
      CALL COULE1(M,M,NFNUL,NIVO1,NFNUL,NIVO2,LVECT,NOMCOU,
     +            M(IACOL),NLC)
      GO TO 2000
C     ------   'SAUV'   ---------------------------------------------
   41 CALL LECTU2(1,NINOPO,NTNOPO)
      CALL LIBCAR(NOMFIC)
      CALL TRUNIT(NFNOPO)
      CALL OUVRIS(NFNOPO,NOMFIC,'UNFORMATTED',0)
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,1014) NINOPO,NOMFIC,NTNOPO
      NTCOU = 0
      NIVOLD = -1
      CALL SAUVER(M,'NOPO',NFNOPO,NINOPO,NTNOPO,NTCOU,NIVOLD,
     +            NZNOPO,19)
      CLOSE(NFNOPO)
      IF ( IMPRE .GT. 2 ) CALL IMNOPO(M,NFNUL,NINOPO,IMPRE)
      GO TO 2000
C     ------   'INTR'   ---------------------------------------------
   42 CALL LIBENT(NINOPO)
      CALL LIBCAR(NOMFIC)
      CALL TRUNIT(NFNOPO)
      CALL OUVRIS(NFNOPO,NOMFIC,'OLD,UNFORMATTED',0)
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,1017) NOMFIC,NINOPO
      CALL SDREST(M,'NOPO',NFNOPO,NINOPO,NZNOPO,19,
     +            NCNO,ICNO)
      CLOSE(NFNOPO)
      GO TO 2000
C     ------   'TUER'   ---------------------------------------------
   43 CALL LIBENT(NBRE)
      IF ( NBRE .EQ. 0 ) GO TO 2000
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,1015) NBRE
      DO 431 J=1,NBRE
         CALL LIBENT(NINOPO)
         IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,1016) NINOPO
         CALL TUERSD(M,'NOPO',NINOPO,1)
  431 CONTINUE
      GO TO 2000
C     ------   'IMPR'   ---------------------------------------------
   44 CALL LIBENT(NINOPO)
      CALL IMNOPO(M,NFNUL,NINOPO,IMPRE)
      GO TO 2000
C     ------   'DESS'   ---------------------------------------------
   45 CALL LIBENT(ITERM1)
      CALL LIBENT(ITERM2)
      CALL LIBENT(IOPT)
      CALL LIBENT(NINOPO)
      ITERM1 = -ABS(ITERM1)
CCCCCCCCCCCCCCCC      CALL TRNODI(M,M,M,NINOPO,ITERM1,ITERM2,IOPT)
      GO TO 2000
C     ------   'EXTR'   --------------------------------------------
   47 CALL LIBENT(NINOPO)
      CALL LIBENT(NINOPS)
      CALL LIBENT(NBREF)
      IF (NBREF .EQ. 0) GOTO 2000
      NBREF= MIN(NBREF,NREFMA)
      DO 471 JJ = 1 , NBREF
  471   CALL LIBENT(REF(JJ))
      CALL TRCOAC(M,M,M,REF,NBREF,0,NINOPO,0,NINOPS)
      GO TO 2000
C     ------   'FIN '   ---------------------------------------------
   46 CALL TUER(':COO',M)
      CALL TUER(':RPC',M)
      IF (NCONT3 .EQ. 1) THEN
         CALL TUER(':COL',M)
      END IF
C 
C     ------ INCLUDE FORMAT STATEMENTS ------
C
C1000 FORMAT(1X,78('&')/,' MODULE APNOP3 : ',20A4,/1X,78('&')/)         #GB
C1001 FORMAT(/,1X,78('-')/1X,A/1X,78('-'))                              #GB
C1002 FORMAT(' %% ERROR APNOP3 : KEYWORD ',A,' UNKNOWN'/)               #GB
C1003 FORMAT(' ** PROCESSING KEYWORD ',A/1X,25('-')/)                   #GB
C1004 FORMAT(' %% ERROR APNOP3 : INPUT DATA POINT ',I6,                 #GB
C    +       ' PROBLEM POINT ',I6)                                      #GB
C1005 FORMAT(' %% ERROR APNOP3 : POINT',I6,' NOT GIVEN'/)               #GB
C1006 FORMAT(' THE',I6,' CHARACTERISTIC POINTS IN THE MESH'//           #GB
C    +77('-'),/,' | POINT  | REFERENCE |        X         |',           #GB
C    +'        Y         |        Z         |'/77('-'))                 #GB
C1007 FORMAT(' | ',I6,' | ',I6,'    | ',G15.7,'  | ',G15.7,'  | ',      #GB
C    +      G15.7,'  |')                                                #GB
C1010 FORMAT(' %% ERROR APNOP3 : PROCESSING OF MANU BEFORE POIN'/)      #GB
C1014 FORMAT(' LEVEL OF FILE NOPO             ( NINOPO ) :',I6/         #GB
C    +       ' NAME OF FILE NOPO            ( NOM_NOPO ) : ',A/         #GB
C    +       ' NUMBER OF ASSOCIATED ARRAYS    ( NTNOPO ) :',I6)         #GB
C1015 FORMAT(' NUMBER OF DS NOPO IN MAIN MEMORY TO ERASE  ( NBRE ) :'   #GB
C    +      ,I6,/)                                                      #GB
C1016 FORMAT(' THE DS NOPO OF LEVEL :',I6,' IS DELETED FROM THE ARRAYS')#GB
C1017 FORMAT(' RESTORE THE DS NOPO INTO MAIN MEMORY WITH NAME: ',A/     #GB
C    +       ' AND LEVEL :',I6)                                         #GB
C
 1000 FORMAT(1X,78('&')/,' MODULE APNOP3 : ',20A4,/1X,78('&')/)         #F
 1001 FORMAT(/,1X,78('-')/1X,A/1X,78('-'))                              #F
 1002 FORMAT(' %% ERREUR APNOP3 : MOT CLE ',A,' INCONNU'/)              #F
 1003 FORMAT(' ** TRAITEMENT DU MOT CLE ',A/1X,30('-')/)                #F
 1004 FORMAT(' %% ERREUR APNOP3 : CARTE POINT ',I6,' PB. POINT ',I6)    #F
 1005 FORMAT(' %% ERREUR APNOP3 : POINT',I6,' NON DONNE'/)              #F
 1006 FORMAT(' LES',I6,' POINTS CARACTERISTIQUES DU MAILLAGE'//         #F
     +77('-'),/,' | POINT  | REFERENCE |        X         |',           #F
     +'        Y         |        Z         |'/77('-'))                 #F
 1007 FORMAT(' | ',I6,' | ',I6,'    | ',G15.7,'  | ',G15.7,'  | ',      #F
     +      G15.7,'  |')                                                #F
 1010 FORMAT(' %% ERREUR APNOP3 : TRAITEMENT DE MANU AVANT POIN'/)      #F
 1014 FORMAT(' NIVEAU DU FICHIER NOPO          ( NINOPO ) :',I6/        #F
     +       ' NOM DU FICHIER NOPO           ( NOM_NOPO ) : ',A/        #F
     +       ' NOMBRE DE TABLEAUX ASSOCIES     ( NTNOPO ) :',I6)        #F
 1015 FORMAT(' NOMBRE DE SD NOPO EN MEMOIRE CENTRALE A TUER  ( NBRE ) :'#F
     +      ,I6,/)                                                      #F
 1016 FORMAT(' LA SD NOPO DE NIVEAU :',I6,' EST SUPPRIMEE DES TABLES')  #F
 1017 FORMAT(' MISE EN MEMOIRE CENTRALE DE LA SD NOPO DE NOM : ',A/     #F
     +       ' DE NIVEAU :',I6)                                         #F
C
      END  
