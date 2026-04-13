      SUBROUTINE MA2D3W(M,XM,DETAIL,ICALL,XYZ23)
      COMMON/UNITES/LECTEW,IMPRIM,FILUNI(30)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    APPEL DE MA2D3D : ICALL =  1 APPEL DIRECT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/TRAVA1/NTITRE(20),NDAETC(13)
      CHARACTER*72 NOMFIC,NOMPRO*20
      DIMENSION M(*),XM(*)
      LOGICAL DETAIL,FONINT
      EXTERNAL XYZ23
  100 FORMAT(1X,15('*')/' APPEL DE MA2D3D : ( EMPILLEMENT ) '
     +      /1X,15('*')/)
  110 FORMAT(' %% ERREUR MA2D3W : REPONSE INCORRECTE '/)
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-'/)
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')
C
      FONINT = .FALSE.
      IF ( ICALL .NE. 0 ) THEN
         WRITE (IMPRIM,100)
      ELSE
         NOMPRO(1:1) = 'E'
         GOTO 21
      ENDIF
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C     ------  CREER LE FICHIER DES DONNEES  ------
   21 CONTINUE
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         IOPT = 0
         DETAIL = .TRUE.
         CALL CNVM23(M,M,NOMFIC,NFIC,DETAIL,IOPT,IBACK)
C     ------  LE FICHIER DES DONNEES EXISTE  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' ) THEN
        IF (ICALL .NE. 0 ) THEN
    2      CONTINUE
            WRITE (IMPRIM,140)
            CALL LIBCAR(NOMFIC)
            NFDATA = 37
            CALL TRUNIT (NFDATA)
            CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
            IF (IOSTAT.NE.0) GOTO 2
            REWIND NFDATA
            CALL LECTEU (NFDATA)
         ENDIF
         CALL LIBENT(IOPT)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
         NFNOPE = 0
         IF ( ICALL .NE. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            CALL TRUNIT (NFNOPE)
            CALL OUVRIS(NFNOPE,NOMFIC,'OLD,UNFORMATTED',0)
         END IF
         CALL LIBENT(NINOPE)
C
         NFNOPS = 0
         IF ( ICALL .NE. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            CALL TRUNIT (NFNOPS)
            CALL OUVRIS(NFNOPS,NOMFIC,'UNFORMATTED',0)
         END IF
         CALL LIBENT(NINOPS)
C         NAUXI = NFNOPS
C
         CALL LIBENT(IZSUP)
         IF ( IZSUP .LT. 2 ) THEN
            CALL LIBRSP(ZINF)
            IF ( IZSUP .EQ. 0 ) THEN
               CALL LIBRSP(ZSUP)
            END IF
         END IF
C
         CALL LIBENT(NPOINT)
C
         CALL LIBENT(NBSEC)
         CALL LIBENT(IDECV)
C         NCGE = 0
         CALL LIBENT(IREF)
         CALL LIBENT(NRINF)
         CALL LIBENT(NRSUP)
         CALL LIBENT(NNREFV)
         CALL LIBENT(NNREFI)
         CALL LIBENT(NNREFS)
C
C    ADRESSAGE ET LECTURE DU TABLEAU NANO DE CORRESPONDANCE
C    ENTRE ANCIENS ET NOUVEAUX NUMEROS DE REFERENCE
C    ----------------------------------------------
         IF ( NNREFV .EQ. 0 ) THEN
            IANANV  = 1
         ELSE
            IANANV  = 0
            LNANV   = 2 * NNREFV
            CALL READRE(1,'NANV',IANANV,LNANV,M,NRET)
            DO 3 I=1,NNREFV
               CALL LECTU2(1,M(IANANV+ 2*I - 2),M(IANANV + 2*I - 1))
    3       CONTINUE
         END IF
         IF ( NNREFI .EQ. 0 ) THEN
            IANANI  = 1
         ELSE
            IANANI  = 0
            LNANI   = 2 * NNREFI
            CALL READRE(1,'NANI',IANANI,LNANI,M,NRET)
            DO 4 I=1,NNREFI
               CALL LECTU2(1,M(IANANI+ 2*I - 2),M(IANANI + 2*I - 1))
    4       CONTINUE
         END IF
         IF ( NNREFS .EQ. 0 ) THEN
            IANANS  = 1
         ELSE
            IANANS  = 0
            LNANS   = 2 * NNREFS
            CALL READRE(1,'NANS',IANANS,LNANS,M,NRET)
            DO 5 I=1,NNREFS
               CALL LECTU2(1,M(IANANS+ 2*I - 2),M(IANANS + 2*I - 1))
    5       CONTINUE
         END IF
C
C    ADRESSAGE ET LECTURE DU TABLEAU DES COTES INTERMEDIAIRES
C    --------------------------------------------------------
         IF ( IDECV .NE. 1  .OR.  IZSUP .GE. 2 ) THEN
            IAZINT  = 1
         ELSE
            IAZINT  = 0
            LZINT   = NBSEC - 2
            CALL READRE(2,'ZINT',IAZINT,LZINT,M,NRET)
            DO 6 I=1,LZINT
               CALL LIBRSP(XM(IAZINT+I-1))
    6       CONTINUE
         END IF
         IF ( IZSUP .LE. 0 ) THEN
            CALL MA2D3D(M,NFNOPE,NINOPE,NFNOPS,NINOPS,IZSUP,
     +               ZINF,ZSUP,NBSEC,IDECV,IREF,NRINF,NRSUP,
     +               NNREFV,M(IANANV),NNREFI,M(IANANI),NNREFS,M(IANANS),
     +               M(IAZINT),FONINT,XYZ23)
         ELSE
C
C   SUBROUTINE XYZ23
C   ----------------
            IF ( IZSUP .GT. 0 ) THEN
               IF ( IZSUP .EQ. 1 ) THEN
                  NFONC = - 1
                  NBRE  = 1
               ELSE
                  NFONC = 1
                  NBRE  = NBSEC
               END IF
               CALL LIBENT(ICOUR)
               IF ( ICOUR .NE. 0 ) THEN
                  IOPT = 1
                  CALL MA2DIN(M,NFDATA,NFONC,NBRE,IOPT,IBACK)
                  FONINT = .TRUE.
               END IF
            END IF
            CALL MA2D3D(M,NFNOPE,NINOPE,NFNOPS,NINOPS,IZSUP,
     +               ZINF,ZSUP,NBSEC,IDECV,IREF,NRINF,NRSUP,
     +               NNREFV,M(IANANV),NNREFI,M(IANANI),NNREFS,M(IANANS),
     +               M(IAZINT),FONINT,XYZ23)
         END IF
         CALL TUER('NANV',M)
         CALL TUER('NANS',M)
         IF ( ICALL .EQ. 0 ) RETURN
         CLOSE(NFNOPS)
         CLOSE(NFNOPE)
         CLOSE(NFDATA)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' .OR. NOMPRO(1:1) .EQ. 'END' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
      END IF
      GO TO 1
      END
