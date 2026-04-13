      SUBROUTINE LIBLEC(TYPE,INTEG,X,D,LGQ,CAR)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     FORMAT LIBRE - LIT UN REEL SIMPLE PRECISION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER INTEG,TYPE
      REAL X
      DOUBLE PRECISION D,D1
      CHARACTER CAR*(*)
      LOGICAL LGQ
C
      SAVE
C
C //////////////////////////////////////////////////////////////////////
C     DEBUT DES COMMON  DU FORMAT LIBRE
C ----------------------------------------
C
      DOUBLE PRECISION RVAL
      INTEGER PTBUF,IVAL,TYPVAL,SIZDEN,CARLUE
C
      INTEGER MXETIQ
      PARAMETER (MXETIQ=20)
      LOGICAL ECHO,SOUFFL
      INTEGER PTETIQ,NUETIQ(MXETIQ),TRACE,LGNETI(MXETIQ),PPILE,KKMODE
C
C     MXID=NOMBRE MAXI D'ID
C     MXVAL=TAILLE DE LA PILE D'EVALUATION DES EXPRESSIONS
C     MXOPER = TAILLE DE LA PILE DES OPERATEURS
C     ID=NOMS DES IDENTIFICATEURS (12 CARAC)
C     VALID= VALEUR DE L'IDENTIFICATEUR
C           C'EST LE NOMBRE D'ELEMENTS DE L'ID
C
      INTEGER MXVAL,MXID,MXOPER
      PARAMETER(MXID=200,MXVAL=100,MXOPER=50)
      DOUBLE PRECISION VALID(MXID)
      INTEGER NBID
      CHARACTER ID(MXID)*12
C
C
      CHARACTER IDENT*256
      CHARACTER IBUF(256)*1,BUF*256,CSTRNG*256
C
       DOUBLE PRECISION RESULT
       INTEGER TYPEAT,LSTRNG
       LOGICAL STRING,ERRLEC,IDEM,ERRSMT
      INTEGER INISCN
      COMMON /LIB001/ RESULT,VALID,RVAL
     +               ,TYPEAT,LSTRNG
     +               ,STRING,ERRLEC,ERRSMT,IDEM
     +               ,INISCN,NBID
     +               ,PTBUF,TYPVAL,IVAL,SIZDEN,CARLUE
     +               ,ECHO,TRACE,PTETIQ,NUETIQ,LGNETI,SOUFFL,PPILE
     +               ,KKMODE
      COMMON /LIB002/ ID, IBUF,BUF,IDENT,CSTRNG
C     FIN DES COMMON  DU FORMAT LIBRE
C ----------------------------------------
C //////////////////////////////////////////////////////////////////////
C
      EXTERNAL LIBANA
      INTEGER  LIBANA
C
C
      INTEGER SIZPIL,PILE(111),DEBUTG
      CHARACTER*27 CERROR(0:4)
C
      INTEGER LECTEU,IMPRIM,INTERA,NFNEWS,NFSAUV,PADUNI(27)
      COMMON /UNITES/ LECTEU,IMPRIM,INTERA,NFNEWS,NFSAUV,PADUNI
      INTEGER FILL1(30),IMPLEC,LECSUI,FILL2
      COMMON /TRAVA1/ FILL1,IMPLEC,LECSUI,FILL2
      INTEGER I
C
      DATA CERROR /
     + ' UNE CHAINE DE CARACTERES ',
     + ' UN ENTIER ',
     + ' UN REEL SIMPLE PRECISION ',
     + ' UN LOGIQUE ',
     + ' UN REEL DOUBLE PRECISION '/
C
      DATA SIZPIL/111/
      STRING=TYPE.EQ.0
      TYPEAT = TYPE
    1 CONTINUE
      LSTRNG = 0
      DEBUTG=1
      LECSUI=36
      IDEM=.FALSE.
      IF(SOUFFL)  WRITE (IMPRIM,1000) CERROR(TYPEAT)
      PPILE=1
      PILE(1)=1
      ERRLEC=.FALSE.
      ERRSMT=.FALSE.
      I=LIBANA(PILE,SIZPIL)
    2 CONTINUE
      IF(ERRLEC) THEN
         WRITE (IMPRIM,2000) CERROR(TYPEAT)
         PTBUF=10000
         GOTO 1
      END IF
      IF(ERRSMT) THEN
         WRITE (IMPRIM,3000) CERROR(TYPEAT)
         IF(PTETIQ.NE.1) THEN
           WRITE (IMPRIM,4000) BUF(1:CARLUE)
           CALL LIBTBK (IMPRIM)
           WRITE (IMPRIM,5000)
          ENDIF
         PTBUF=10000
         GOTO 1
      END IF
      IF(IDEM) THEN
        WRITE (IMPRIM,6000)
        RETURN
      ENDIF
      IF(STRING)THEN
        CAR=CSTRNG(1:LSTRNG)
        INTEG=MIN(LSTRNG,LEN(CAR))
C        WRITE (IMPRIM,7000) CAR
      ELSE
        IF(TYPEAT.EQ.4) THEN
          D=RESULT
        ELSEIF(TYPEAT.EQ.2) THEN
          D1 = MAX(RESULT,-DBLE(RINFO('GRAND')))
          X=MIN(D1,DBLE(RINFO('GRAND')))
        ELSEIF(TYPEAT.EQ.3) THEN
          IF(RESULT.EQ.0.D0) THEN
           LGQ=.FALSE.
          ELSEIF(RESULT.EQ.1.D0) THEN
           LGQ=.TRUE.
          ELSE
           ERRSMT=.TRUE.
           GOTO 2
          ENDIF
        ELSEIF(TYPEAT.EQ.1) THEN
          D1 = MIN(RESULT,DBLE(IINFO('GRAND')))
          INTEG=INT(MAX(D1,-DBLE(IINFO('GRAND'))))
C        WRITE (IMPRIM,8000) RESULT, I
        END IF
      ENDIF
C
C1000 FORMAT('ENTER ', A /)                                             #GB
C2000 FORMAT('READ ERROR IN THE SYNTAX '                                #GB
C    +          ,',EXPECTED ',A /)                                      #GB
C3000 FORMAT('READ ERROR IN THE SYMANTICS,'                             #GB
C    +          ,'EXPECTED',A /)                                        #GB
C4000 FORMAT('LINE:',A /)                                               #GB
C5000 FORMAT('FATAL ERROR LIBLEC'/ )                                    #GB
C6000 FORMAT('FOUND IDEM(VALUE NOT CHANGED)'/ )                         #GB
C7000 FORMAT(' STRING = ''',A,'''' / )                                  #GB
C8000 FORMAT('RESULT = ',G15.7 ,'I =', I10 )                            #GB
C
 1000 FORMAT('ENTREZ ', A /)                                            #F
 2000 FORMAT('ERREUR DE LECTURE DANS LA SYNTAXE '                       #F
     +          ,',ON ATTENDAIT ',A /)                                  #F
 3000 FORMAT('ERREUR DE LECTURE DANS LA SEMANTIQUE,'                    #F
     +          ,'ON ATTENDAIT',A /)                                    #F
 4000 FORMAT('LIGNE:',A /)                                              #F
 5000 FORMAT('FATALE ERREUR LIBLEC' )                                   #F
 6000 FORMAT('ON A TROUVE IDEM(ON NE CHANGE PAS LA VALEUR)' )           #F
 7000 FORMAT(' CHAINE = ''',A,''''  )                                   #F
 8000 FORMAT('RESULT = ',G15.7 ,'I =', I10 )                            #F
C
      END
