       SUBROUTINE APNOPO(M,XM,FFRONT)  
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPELLE A L' AIDE DE CARTES DONNEES TOUS LES MODULES
C  ---   POUR GENERER LA S.D. NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGE  INRIA 1983
C  .....................................................................
      PARAMETER (LMTCL1=3,LMTCL2=7,LMTCL3=15,LMTCL4=8,NREFMA=100)
      CHARACTER*4 MTCL1(LMTCL1),MTCL2(LMTCL2),MTCL3(LMTCL3),
     +   MTCL4(LMTCL4)
      CHARACTER*68 TEXTE,NOMCOU*4,NOMFIC*35,BUFF*4
      INTEGER REF(NREFMA)
      LOGICAL FONINT
      EXTERNAL FFRONT
      DIMENSION M(*),XM(*),ITYP(1),NB(4),TRANS(12)
      COMMON /UNITES/ LECTEV,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDAT(2),NOMCRE(6),LONREE,IMPRE,IMPLEC,
     +              IFILL(2)
      COMMON /COMCOU/ NCOU,IACOU,LCOU,NFSCRA,NPAR1,NPAR2
      COMMON /ALNOPO/NZNOPO(19)
      DATA MTCL1/'COUR','POIN','LIGN'/
      DATA MTCL2/'QUAC','TRIC','TRIA','TRIH','MANU','BARR','OBJE'/
      DATA MTCL3/'TRAN','ROTA','SYMD','DILA','RECO','Q4T ','RETR',
     +           'AFFL','ADPO','RENC','RENE','NUME','AIGU','REGU',
     +           'COUL'/
      DATA MTCL4/'SAUV','INTR','TUER','IMPR','DESS','EXTR','FIN '
     +           ,'F   '/
C
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,1000) NTITRE
      NFNUL = 0
      LCOU  = 0
      FONINT = .FALSE.
      NBRCOU = 0
      NBRINT = 0
      IANUIN = 1
      IEPOIN = 0
      IELIGN = 0
C     NFNOPO = 10
      NTCOU  = 0
      NFSCRA = 0
      LCOMAX = 0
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
      IF ( ILIST .NE. 4  .OR.  NOMCLE .LT. 5 ) CALL LIBENT(IMPRE)
      IF ( IMPRE .EQ. 10 ) IMPRE = IMPRE + 1
      IF ( IMPRE .GT. 1 ) IMPRE = IMPRE - 1
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,1001) TEXTE
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,1003) TEXTE(1:4)
      IF ( ILIST .EQ. 1 ) THEN
         GO TO (11,12,13),NOMCLE
      ELSE IF ( ILIST .EQ. 2 ) THEN
         GO TO (21,21,21,21,22,21,23),NOMCLE
      ELSE IF ( ILIST .EQ. 3 ) THEN
         GO TO (31,31,31,31,31,32,33,34,35,36,36,31,31,31,37),NOMCLE
      ELSE IF ( ILIST .EQ. 4 ) THEN
         GO TO (41,42,43,44,45,47,46,46),NOMCLE
      END IF
C     ------   'COUR'   --------------------------------------------
   11 FONINT = .TRUE.
      LCOMAX = 99
      IF ( NFSCRA .EQ. 0 ) THEN
         CALL FONINI(M,500+100*LCOMAX,ICODE)
         IF ( ICODE .GT. 0 ) GO TO 112
         NCOU  = ICHAR4(':COU')
         CALL READRE(1,':COU',IACOU,LCOMAX,M,IRET)
         DO 111 I = 1,LCOMAX
            M(IACOU-1+I) = -1
  111    CONTINUE
         IMPOLD = IMPLEC
         IF ( IMPRE .GT. 2 ) IMPLEC = 1
         CALL TRUNIT(NFSCRA)
         CALL OUVRIS(NFSCRA,' ','SCRATCH,UNFORMATTED',0)
      END IF
      LCOU = LCOMAX
      CALL FONDEN(M,M(IACOU),LCOU,ICODE)
      NTCOU = 1
      IMPLEC = IMPOLD
      IF ( ICODE .EQ. 0 ) GO TO 2000
  112 STOP
C     ------   'POIN'   --------------------------------------------
   12 CALL LIBENT(NPOINT)
      IELECT = 0
      IF ( NPOINT .LT. 0 ) THEN
         IELECT = 1
         NPOINT = - NPOINT
      END IF
C
C    ADRESSAGE  ( REFERENCE DES POINTS , COORDONNEES , POINTEUR ) --
C    ---------
      CALL READRE(1,':RPC',IANRPC,NPOINT  ,M,IRET)
      CALL READRE(2,':COO',IACOOP,2*NPOINT,M,IRET)
      CALL READRE(1,':POI',IAPPOI,NPOINT  ,M,IRET)
      DO 121 I=1,NPOINT
         M(IAPPOI + I - 1) = 0
  121 CONTINUE
C
C    LECTURE DES NPOINT POINTS
C    -------------------------
      IERR = 0
      IF ( IELECT .EQ. 0 ) THEN
C        ---   LECTURE DES POINTS SUR LE DATA   ---
         DO 122 I=1,NPOINT
            CALL LIBENT(I1)
            CALL LIBENT(M(IANRPC-1+I1))
            CALL LIBRSP(XM(IACOOP+2*I1-2))
            CALL LIBRSP(XM(IACOOP+2*I1-1))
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
     +                    XM(IACOOP+2*I-2),XM(IACOOP+2*I-1),I=1,NPOINT)
      DO 124 I=1,NPOINT
         IF ( M(IAPPOI+I-1) ) 123,123,124
  123    IERR = 1
         WRITE (IMPRIM,1005) I
  124 CONTINUE
      IF ( IERR .GT. 0 ) STOP
      IEPOIN = 1
      CALL TUER(':POI',M)
      GO TO 2000
C     ------   'LIGN'   --------------------------------------------
   13 IF ( IEPOIN .NE. 1 ) GO TO 131
      CALL TUER(':INT',M)
      CALL TUER(':RAI',M)
      CALL LIBENT(NLDM)
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,1008) NLDM
C    ----------  ADRESSAGES ( DESCRIPTION , RAISON , INTERMEDIAIRES
C                                                   COORDONNEES ) --
      CALL READRE(1,':LIG',IALIGN,5*NLDM,M,IRET)
      CALL READRE(1,':CLI',ICENTR,NLDM,M,IRET)
      CALL READRE(2,':RAI',IARAIS,NLDM,M,IRET)
      CALL MAXTAM(M,IAINT,LINT)
      CALL READRE(1,':INT',IAINT,LINT,M,IRET)
C
      CALL LIRLIG(M,NLDM,NMNOEL,NPOINT,M(IALIGN),M(IAINT),LINT,
     +            M(IARAIS),M(ICENTR),NBRCOU)
      CALL READRE(1,':INT',IAINT,LINT,M,IRET)
      LCOOL  = 2 * NLDM * NMNOEL
      CALL READRE(1,':COL',IACOOL,LCOOL,M,IRET)
C    ----------  APPEL       ----------
      CALL COLIGN(M,NLDM,NMNOEL,NPOINT,M(IACOOP),M(IALIGN),M(IAINT),
     +            M(IARAIS),M(IACOOL),M(ICENTR),FONINT,FFRONT)
      CALL TUER(':CLI',M)
      IELIGN = 1
      GO TO 2000
C     ERREUR
  131 WRITE (IMPRIM,1009)
      STOP
C     ------   'QUAC TRIC TRIA TRIH BARR'  --------------------------
   21 IF ( IEPOIN+IELIGN .EQ. 2 ) GO TO 211
C     ERREUR
      IF ( IELIGN .EQ. 0 ) THEN
        IALIGN = 0
        IALLSD = 0
        NTNC   = 0
      ELSE
         WRITE (IMPRIM,1010)
         STOP
      END IF
C                                                 LIGNES   -----
  211 CALL LECTU4(1,NIVO1,NUDSD,NBLSD,NS1L)
      NPROPA = NS1L
      LLLSD  = NBLSD
      IF ( LLLSD .NE. 0 ) THEN
         CALL READRE(1,':LSD',IALLSD,LLLSD,M,IRET)
         CALL LECTUT(1,M(IALLSD),NBLSD)
         IF ( IMPRE .GT. 2 ) THEN
            IF ( NS1L .GT. 0 ) THEN
               WRITE (IMPRIM,1113) NUDSD,M(IALLSD),NS1L,NBLSD,
     +                    (M(IALLSD-1+II),II=1,NBLSD)
            ELSE
               WRITE (IMPRIM,1213) NUDSD,M(IALLSD),NS1L,NBLSD,
     +                    (M(IALLSD-1+II),II=1,NBLSD)
            END IF
         END IF
C
C    TRAITEMENT DU SOUS DOMAINE
C    NOMBRE TOTAL DES NOEUDS DU CONTOUR = NTNC
C    -----------------------------------------
         NTNC = - NBLSD
         DO 212 I=1,NBLSD
            NOLIGN = M(IALLSD-1+I)
            IAL    = IALIGN + 5*(NOLIGN-1)
            NTNC   = NTNC + M(IAL)
  212    CONTINUE
      END IF
C
      IAPOID = 1
      IF ( NOMCLE .EQ. 1 ) THEN
C     ------   'QUAC'   --------------------------------------------
         CALL LECTU2(1,IMAX,NQUAD)
      ELSE IF ( NOMCLE .EQ. 2 ) THEN
C     ------   'TRIC"   --------------------------------------------
         CALL LIBENT(IMAX)
      END IF
C     ------   'BARR'   ---------------------------------------
      IF ( NOMCLE .NE. 4  .AND. NOMCLE .NE. 3 ) THEN
         IATACO = IALIGN
         NCOMP  = 1
      ELSE
C     ------   'TRIH'   --------------------------------------------
         CALL LIRHER(M,M,NCOMP,IATACO,NBRINT,IAPOID,IANUIN,IOPTHE,
     +               NFNOCO,NINOCO,NFBCO,NIBCO)
         IF ( NBRINT .EQ. 0 ) THEN
            IANUIN = IATACO 
            IAPOID = 1
         END IF
      END IF
C 
C    APPEL DES MAILLEURS AUTOMATIQUES
C    --------------------------------
      CALL AUTOMA(M,M(IALIGN),IACOOL,NMNOEL,M(IAINT),
     +            M(IACOOP),M(IANRPC),NPOINT,NUDSD,
     +            NBLSD,M(IALLSD),NS1L,NTNC,NCOMP,M(IATACO),NPROPA,
     +            NBRINT,M(IAPOID),M(IANUIN),IOPTHE,NQUAD,NOMCLE,
     +            IMAX,NIVO1,NFNOCO,NINOCO,NFBCO,NIBCO)
      CALL TUER(':LSD',M)
      CALL TUER(':TAC',M)
C
      GO TO 2000
C     ------   'MANU'   --------------------------------------------
   22 IF ( IEPOIN .NE. 1 ) GO TO 131
      CALL LECTU2(1,NIVO1,NE)
      CALL TUERSD(M,'NOPO',NIVO1,1)
C
C    ADRESSAGES
C    ---------- ( TYPE , S-D , NUMERO DES SOMMETS - REFERENCES )     ---
      CALL READRE(1,':NUM',IANUM ,6*NE,M,IRET)
      CALL READRE(1,':RES',IAREFS,4*NE,M,IRET)
      CALL READRE(1,':REA',IAREFA,4*NE,M,IRET)
C
      I1 = IANUM
      I2 = IAREFS
      I3 = IAREFA
      DO 222 I=1,NE
         CALL LIBENT(NTYP)
         LONGS = NBSOME(NTYP)
         LONGA = NBARET(NTYP)
         LONG  = LONGS + 1
         M( I1 ) = NTYP
         CALL LECTUT(1,M( I1 + 1 ),LONG)
         DO 221 J=1,LONGS
            NUM = M( I1 + J + 1 )
            M( I2 + J - 1 ) = M( IANRPC + NUM - 1 )
  221    CONTINUE
         IF ( LONGA .NE. 0 ) CALL LECTUT(1,M( I3 ) ,LONGA)
         I1 = I1 + LONG  + 1
         I2 = I2 + LONGS
         I3 = I3 + LONGA
  222 CONTINUE
C             COORDONNEES DES POINTS  , NUMEROS COMPRESSES           ---
      CALL READRE(2,':COP',IACORA,8*NE,M,IRET)
      CALL READRE(1,':NUC',IANUC,4*NE,M,IRET)
C
      CALL RENUS(M(IANUM),NE,M(IANUC),NP,M(IANUM))
C
      I2 = IACORA
      DO 223 J=1,NP
         I1 = IACOOP + 2 * ( M( IANUC + J - 1 ) - 1 )
         CALL TRTATA(M(I1),M(I2),2)
         I2 = I2 + 2
  223 CONTINUE
      CALL TUER(':NUC',M)
C
      NDIM = 2
      CALL CONOPO(M,M,NDIM,NE,NP,IANUM,IAREFS,IAREFA,IAREFA,IACORA,
     +            NFNUL,NIVO1)
      CALL TUER(':NUM',M)
      CALL TUER(':RES',M)
      CALL TUER(':REA',M)
      CALL TUER(':COP',M)
      GO TO 2000
C     ------   'OBJE'   --------------------------------------------
   23 CALL LIBENT(NIVO1)
      CALL LIBENT(NCGE)
      CALL LIBENT(IREF)
      CALL MAOBJE(M,M,NCGE,IREF,NFNUL,NIVO1)
      GO TO 2000
C     ------   'SYMD TRAN ROTA DILA RECO AIGU REGU NUME' -----------
   31 CALL LECTU2(1,NIVO1,NIVO2)
      IF ( NOMCLE .EQ. 13 ) THEN
C     ------   'AIGU'   --------------------------------------------
         NBITER = 5
         NOPTIO = 1
         CALL AIGUNO(M,NOPTIO,NBITER,NFNUL,NIVO1,NFNUL,NIVO2)
         GO TO 2000
      END IF
      IF ( NOMCLE .EQ. 14 ) THEN
C     ------   'REGU'   --------------------------------------------
         NBRREG = 5
         IF ( NBRINT .NE. 0 ) THEN
            DO 316 I=1,NBRINT
               M(IANUIN+I-1) = NTNC + I
  316       CONTINUE
         END IF
         CALL REGMA2(M,NFNUL,NIVO1,NFNUL,NIVO2,NBRREG,M(IANUIN),NBRINT)
         NBRINT = 0
         GO TO 2000
      END IF
      IF ( NOMCLE .EQ. 5 ) THEN
C     ------   'RECO'   --------------------------------------------
         CALL LIBENT(NIVO3)
         CALL LIBRSP(EPS)
         CALL LIBENT(IOPT)
      END IF
      CALL LECTU2(1,NBNNF,NBNNSD)
      IANNF  = 1
      IF ( NBNNF .LE. 0 ) GO TO 312
C                                            NUMERO  FRONTIERE --
      LNNF   = 2 * NBNNF
      CALL READRE(1,'NNF ',IANNF ,LNNF,M,IRET)
      IADR = IANNF
      DO 311 I =1,NBNNF
         CALL LECTU2(1,NUMOLD,NUMNEW)
         M(IADR)   = NUMOLD
         M(IADR+1) = NUMNEW
         IF ( LCOMAX .EQ. 99 ) THEN
            IF ( M(IACOU+NUMOLD-1) .NE. -1 ) THEN
               WRITE (IMPRIM,1019) NUMOLD,NUMOLD,NUMNEW,NUMNEW
            END IF
         END IF
         IADR = IADR + 2
  311 CONTINUE
C                                                  NUMERO S.D --
  312 CONTINUE
      IANNSD = 1
      IF ( NBNNSD .LE. 0 ) GO TO 314
      LNDSD  = 2 * NBNNSD
      CALL READRE(1,'NNSD',IANNSD,LNDSD,M,IRET)
      IADR = IANNSD
      DO 313 I =1,NBNNSD
         CALL LECTU2(1,M(IADR),M(IADR+1))
         IADR = IADR + 2
  313 CONTINUE
C
  314 CONTINUE
      IF ( NOMCLE .EQ. 12 ) THEN
C     ------   'NUME'   --------------------------------------------
         NIVO3 = NIVO1
         NIVO4 = NIVO2
         IF ( NBNNF .EQ. 0 .AND.  NBNNSD .EQ. 0 ) GO TO 315
         ITYP(1) = 0
         CALL MODNOP(M,NFNUL,NIVO3,NFNUL,NIVO4,1,ITYP(1),TRANS,0,
     +               NBNNF,M(IANNF),NBNNSD,M(IANNSD))
       GO TO 315
       ENDIF
      IF ( NOMCLE .EQ. 1 ) THEN
C     ------   'TRAN'   --------------------------------------------
         CALL AZEROR(12,1,1,TRANS)
         CALL LIBRSP(TRANS(1))
         CALL LIBRSP(TRANS(2))
         ITYP(1) = 1
         CALL MODNOP(M,NFNUL,NIVO1,NFNUL,NIVO2,1,ITYP(1),TRANS,0,
     +               NBNNF,M(IANNF),NBNNSD,M(IANNSD))
      END IF
C
      IF ( NOMCLE .EQ. 2 ) THEN
C     ------   'ROTA'   --------------------------------------------
         CALL AZEROR(12,1,1,TRANS)
         CALL LIBRSP(TRANS(7))
         CALL LIBRSP(TRANS(4))
         CALL LIBRSP(TRANS(5))
         TRANS(3) = 1.
         ITYP(1) = 3
         CALL MODNOP(M,NFNUL,NIVO1,NFNUL,NIVO2,1,ITYP(1),TRANS,0,
     +               NBNNF,M(IANNF),NBNNSD,M(IANNSD))
      END IF
      IF ( NOMCLE .EQ. 3 ) THEN
C     ------   'SYMD'   --------------------------------------------
         CALL AZEROR(12,1,1,TRANS)
         CALL LIBRSP(TRANS(1))
         CALL LIBRSP(TRANS(2))
         CALL LIBRSP(TRANS(3))
         ITYP(1) = 2
         CALL MODNOP(M,NFNUL,NIVO1,NFNUL,NIVO2,1,ITYP(1),TRANS,1,
     +               NBNNF,M(IANNF),NBNNSD,M(IANNSD))
      END IF
      IF ( NOMCLE .EQ. 4 ) THEN
C     ------   'DILA'   --------------------------------------------
         CALL AZEROR(12,1,1,TRANS)
         CALL LIBRSP(TRANS(1))
         CALL LIBRSP(TRANS(2))
         CALL LIBRSP(TRANS(4))
         CALL LIBRSP(TRANS(5))
         ITYP(1) = 4
         CALL MODNOP(M,NFNUL,NIVO1,NFNUL,NIVO2,1,ITYP(1),TRANS,0,
     +               NBNNF,M(IANNF),NBNNSD,M(IANNSD))
      END IF
      IF ( NOMCLE .EQ. 5 ) THEN
C     ------   'RECO'   --------------------------------------------
         NTAB = 0
         CALL RECOLC(M,M,EPS,NFNUL,NIVO1,NFNUL,NIVO2,IOPT,NTAB,NFNUL,
     +               NFNUL,NFNUL,NFNUL,NFNUL,NIVO3,NTAB,NFNUL,NFNUL,
     +               NTAB)
         NIVO4 = NIVO3
         IF ( NBNNF .EQ. 0 .AND.  NBNNSD .EQ. 0 ) GO TO 317
         ITYP(1) = 0
         CALL MODNOP(M,NFNUL,NIVO3,NFNUL,NIVO4,1,ITYP(1),TRANS,0,
     +               NBNNF,M(IANNF),NBNNSD,M(IANNSD))
  317    CONTINUE
      END IF
  315    CONTINUE
      IF ( NBNNF .GT. 0 )  CALL TUER('NNF ',M)
      IF ( NBNNSD .GT. 0 ) CALL TUER('NNSD',M)
      GO TO 2000
C     ------   'Q4T '   --------------------------------------------
   32 CALL LECTU2(1,NIVO1,NIVO2)
      CALL QUA4TR(M,M,NFNUL,NIVO1,NFNUL,NIVO2)
      GO TO 2000
C     ------   'RETR'   --------------------------------------------
   33 CALL LECTU2(1,NIVO1,NIVO2)
      CALL LIBENT(N)
      LONG = MAX(LCOU,NBRCOU)
      IAFRR = 1
      LFRR  = 0
      IF ( LONG .EQ. 0 ) GO TO 332
      CALL READRE(1,':FRR',IAFRR,LONG,M,IRET)
      DO 331 J=1,LONG
         IF ( M(IACOU + J - 1 ) .NE. - 1 ) THEN
            LFRR = LFRR + 1
            M(IAFRR + LFRR - 1 ) = J
         END IF
  331 CONTINUE
  332 CONTINUE 
      IF (N .GT. 0) THEN
         CALL RETRIN(M,NFNUL,NIVO1,NFNUL,NIVO2,NFNUL,N,LFRR,M(IAFRR),
     +            FONINT,FFRONT)   
      ELSE IF ( N .EQ. - 1 ) THEN
         CALL  NOTR3T(M,NFNUL,NIVO1,NFNUL,NIVO2)
      ELSE 
         WRITE (IMPRIM,1020)
         STOP
      END IF
      IF ( LFRR .NE. 0 ) CALL TUER(':FRR',M)
      GO TO 2000
C     ------   'AFFL'   --------------------------------------------
   34 CALL LECTU4(1,NIVO1,NIVO2,NQUAD,LSAT)
C                                       NUMERO DES SOMMETS A TRAITER --
      CALL READRE(1,':SAT',IASAT ,LSAT,M,IRET)
      CALL LECTUT(1,M(IASAT),LSAT)
      LONG = MAX(LCOU,NBRCOU)
      LFRR = 0
      IF (LONG .NE. 0) THEN
         CALL READRE(1,':FRR',IAFRR,LONG,M,IRET)
         DO 341 J = 1 , LONG
            IF (M(IACOU + J - 1) .NE. -1) THEN
               LFRR = LFRR + 1
               M(IAFRR + LFRR - 1) = J
            END IF
  341    CONTINUE
      ENDIF
      CALL AFFNOP(M,NFNUL,NIVO1,NFNUL,NIVO2,NQUAD,LSAT,M(IASAT),LFRR,
     +            M(IAFRR),FONINT,FFRONT)
      CALL TUER(':SAT',M)
      GO TO 2000
C     ------   'ADPO'   --------------------------------------------
   35 CALL LECTU2(1,NIVO1,NIVO2)
      CALL LECTU4(1,N1,ISET,ISEQ,NOESOM)
      CALL ADPNOP(M,N1,ISET,ISEQ,0,0,0,NOESOM,NFNUL,NIVO1,NFNUL,NIVO2)
      GO TO 2000
C     ------   'RENC RENE'   ---------------------------------------
   36 CALL LECTU2(1,NIVO1,NIVO2)
      ICODE = 0
      IF ( NOMCLE .EQ. 11 ) ICODE = 1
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
C     ------   'SAUV'   --------------------------------------------
   41 CALL LECTU2(1,NINOPO,NTNOPO)
      CALL LIBCAR(NOMFIC)
      CALL TRUNIT(NFNOPO)
      CALL OUVRIS(NFNOPO,NOMFIC,'UNFORMATTED',0)
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,1014) NINOPO,NOMFIC,NTNOPO
      CALL SAUVER(M,'NOPO',NFNOPO,NINOPO,NTNOPO,NTCOU,NTCOU,NZNOPO,19)
      CLOSE(NFNOPO)
      IF ( IMPRE .GT. 2 ) CALL IMNOPO(M,NFNUL,NINOPO,IMPRE)
      GO TO 2000
C     ------   'INTR'   --------------------------------------------
   42 CALL LIBENT(NINOPO)
      CALL LIBCAR(NOMFIC)
      CALL TRUNIT(NFNOPO)
      CALL OUVRIS(NFNOPO,NOMFIC,'OLD,UNFORMATTED',0)
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,1017) NOMFIC,NINOPO
      CALL INTRNO(M,NINOPO,NFNOPO,NZNOPO,NTAB,NTCOU,LCOMAX)
      IF (NTAB .EQ. 0) THEN
         FONINT = .FALSE.
      ELSE
         FONINT = .TRUE.
      ENDIF
      GO TO 2000
C     ------   'TUER'   --------------------------------------------
   43 CALL LIBENT(NBRE)
      IF ( NBRE .EQ. 0 ) GO TO 2000
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,1015) NBRE
      DO 431 J=1,NBRE
         CALL LIBENT(NINOPO)
         IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,1016) NINOPO
         CALL TUERSD(M,'NOPO',NINOPO,0)
  431 CONTINUE
      GO TO 2000
C     ------   'IMPR'   --------------------------------------------
   44 CALL LIBENT(NINOPO)
      CALL IMNOPO(M,NFNUL,NINOPO,IMPRE)
      GO TO 2000
C     ------   'DESS'   --------------------------------------------
   45 CALL LIBENT(ITERM1)
      CALL LIBENT(ITERM2)
      ITERM1 = - ABS(ITERM1)
      CALL LIBENT(IOPT)
      CALL LIBENT(NINOPO)
CCCCCCCCC      CALL TRNODI(M,M,M,NINOPO,ITERM1,ITERM2,IOPT)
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
C     ------   'FIN '   --------------------------------------------
   46 CALL TUER(':COO',M)
      CALL TUER(':RPC',M)
      CALL TUER(':INT',M)
      CALL TUER(':RAI',M)
      IF ( NBRINT .NE. 0 ) CALL TUER(':NUI',M)
      IF (IELIGN .EQ. 1) THEN
         CALL TUER(':COL',M)
         CALL TUER(':LIG',M)
      END IF
      IF ( NTCOU .NE. 0 ) THEN
         CLOSE(NFSCRA)
         NFSCRA = 0
      END IF
      IF ( LCOU .EQ. 0 ) GO TO 452
      CALL TUER(':COU',M)
      CALL FONTER(M)
  452 CONTINUE 
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,1018)
C
C     ------ INCLUDE FORMATS ------
C
C1000 FORMAT(/1X,78('&')/,' MODULE APNOPO : ',20A4,/1X,78('&')/)        #GB
C1001 FORMAT(/,1X,78('-')/1X,A/1X,78('-'))                              #GB
C1002 FORMAT(' %% ERROR APNOPO : KEYWORD ',A,' NOT KNOWN'/)             #GB
C1003 FORMAT(' ** PROCESSING OF KEYWORD ',A/1X,30('-')/)                #GB
C1004 FORMAT(' %% ERROR APNOPO : MAP POINT ',I6,' PB. POINT ',I6)       #GB
C1005 FORMAT(' %% ERROR APNOPO : POINT',I6,' NOT GIVEN'/)               #GB
C1006 FORMAT(' THE',I6,' CHARACTERISTIC POINTS OF THE MESH'//           #GB
C    +62('-'),/,' | POINT  | REFERENCE |        X         |        Y    #GB
C    +     |',/,62('-'))                                                #GB
C1007 FORMAT(' | ',I6,' | ',I6,'    | ',G15.7,'  | ',G15.7,'  |')       #GB
C1008 FORMAT(' THERE ARE ',I6,' LINES ')                                #GB
C1009 FORMAT(' %% ERROR APNOPO : POINTS NOT SPECIFIED')                 #GB
C1010 FORMAT(' %% ERROR APNOPO : POINTS OR LINES NOT SPECIFIED')        #GB
C1113 FORMAT(' NUMBER OF THE SUB-DOMAIN             (NUDSD) :',I6/      #GB
C    +       ' DOMAIN TO THE LEFT OF LINE ',I4, '   (NS1L1) :',I6/      #GB
C    +       ' LIST OF THE ',I5,' LINES OF CONTOUR  :',(T40,6I6))       #GB
C1213 FORMAT(' NUMBER OF THE SUB-DOMAIN             (NUDSD) :',I6/      #GB
C    +       ' DOMAIN TO THE RIGHT OF LINE ',I4,  ' (NS1L1) :',I6/      #GB
C    +       ' LIST OF THE ',I5,' LINES OF CONTOUR  :',(T40,6I6))       #GB
C1014 FORMAT(/' LEVEL OF THE D.S. NOPO                 (NINOPO) :',I6/  #GB
C    +        ' NAME OF FILE NOPO                    (NOM_NOPO) :',A/   #GB
C    +        ' NUMBER OF EXTRA ARRAYS ASSOCIATED      (NTNOPO) :',I6)  #GB
C1015 FORMAT(' NUMBER OF D.S. IN CENTRAL MEMORY TO ERASE( NBRE ) :',I6/)#GB
C1016 FORMAT(' THE D.S. OF LEVEL :',I6,' IS ERASED FROM THE TABLES')    #GB
C1017 FORMAT(' LOAD INTO CENTRAL MEMORY THE D.S. WITH NAME : ',A/       #GB
C    +       ' DOF LEVEL :',I6)                                         #GB
C1018 FORMAT(/1X,78('&')/,' END OF MODULE APNOPO  '/1X,78('&')/)        #GB
C1019 FORMAT(' ** WARNING APNOPO : THE REFERENCE ',I6,' IS DEFINED BY', #GB
C    +       ' THE CURVE ',I6/                                          #GB
C    +       '    HAVE YOU SPECIFIED THE CURVE    ',I6,' TO DEFINE THE '#GB
C    +      ,'REFERENCE ',I6)                                           #GB
C1020 FORMAT(' %% ERROR APNOPO : INCOMPATIBLE SPLITING PARAMETER'/)     #GB
C
 1000 FORMAT(1X,78('&')/,' MODULE APNOPO : ',20A4,/1X,78('&')/)         #F
 1001 FORMAT(/,1X,78('-')/1X,A/1X,78('-'))                              #F
 1002 FORMAT(' %% ERREUR APNOPO : MOT CLE ',A,' INCONNU'/)              #F
 1003 FORMAT(' ** TRAITEMENT DU MOT CLE ',A/1X,30('-')/)                #F
 1004 FORMAT(' %% ERREUR APNOPO : CARTE POINT ',I6,' PB. POINT ',I6)    #F
 1005 FORMAT(' %% ERREUR APNOPO : POINT',I6,' NON DONNE'/)              #F
 1006 FORMAT(' LES',I6,' POINTS CARACTERISTIQUES DU MAILLAGE'//         #F
     +62('-'),/,' | POINT  | REFERENCE |        X         |        Y    #F
     +     |',/,62('-'))                                                #F
 1007 FORMAT(' | ',I6,' | ',I6,'    | ',G15.7,'  | ',G15.7,'  |')       #F
 1008 FORMAT(' IL Y A ',I6,' LIGNES ')                                  #F
 1009 FORMAT(' %% ERREUR APNOPO : POINTS NON FOURNIS')                  #F
 1010 FORMAT(' %% ERREUR APNOPO : POINTS OU LIGNES NON FOURNIS')        #F
 1113 FORMAT(' NUMERO DU SOUS-DOMAINE     ( NUDSD ) :',I6/              #F
     +       ' DOMAINE A GAUCHE DE LA LIGNE ',I4, ' ( NS1L1 ) :',I6/    #F
     +       ' LISTE DES ',I5,' LIGNES DU CONTOUR  :',(T40,6I6))        #F
 1213 FORMAT(' NUMERO DU SOUS-DOMAINE     ( NUDSD ) :',I6/              #F
     +       ' DOMAINE A DROITE DE LA LIGNE ',I4, ' ( NS1L1 ) :',I6/    #F
     +       ' LISTE DES ',I5,' LIGNES DU CONTOUR  :',(T40,6I6))        #F
 1014 FORMAT(' NIVEAU DE LA S.D. NOPO                 ( NINOPO ) :',I6/ #F
     +       ' NOM DU FICHIER NOPO                  ( NOM_NOPO ) : ',A/ #F
     +       ' NOMBRE DE TABLEAUX A ASSOCIER EN PLUS  ( NTNOPO ) :',I6) #F
 1015 FORMAT(' NOMBRE DE S.D. EN MEMOIRE CENTRALE A TUER( NBRE ) :',I6/)#F
 1016 FORMAT(' LA S.D. DE NIVEAU :',I6,' EST SUPPRIMEE DES TABLES')     #F
 1017 FORMAT(' MISE EN MEMOIRE CENTRALE DE LA S.D. DE NOM : ',A/        #F
     +       ' DE NIVEAU :',I6)                                         #F
 1018 FORMAT(1X,78('&')/,' FIN DU MODULE APNOPO  '/1X,78('&')/)         #F
 1019 FORMAT(' ** WARNING APNOPO : LA REFERENCE ',I6,' EST DEFINIE PAR',#F
     +       ' LA COURBE ',I6/                                          #F
     +       '    AVEZ VOUS FOURNI LA COURBE    ',I6,' POUR DEFINIR LA '#F
     +      ,'REFERENCE ',I6)                                           #F
 1020 FORMAT(' %% ERREUR APNOPO : PARAMETRE DE DECOUPE INCOMPATIBLE'/)  #F
C
      END
