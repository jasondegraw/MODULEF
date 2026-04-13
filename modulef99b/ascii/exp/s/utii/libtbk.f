      SUBROUTINE LIBTBK(IMPRIM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     FORMAT LIBRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER IMPRIM,I,J,IO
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
      CHARACTER*50 NOMFIC,FMT*11,ACC*10
      LOGICAL OP
      WRITE (IMPRIM,1000)
      WRITE (IMPRIM,1005)
      DO 10 I=1,PTETIQ
        NOMFIC=' '
        INQUIRE(UNIT=NUETIQ(I),NAME=NOMFIC)
        WRITE (IMPRIM,1010) I,LGNETI(I),NUETIQ(I),NOMFIC
   10 CONTINUE
      WRITE (IMPRIM,1015)
      WRITE (IMPRIM,1020)
      WRITE (IMPRIM,1025)
      WRITE (IMPRIM,1030)
      DO 30 I=1,99
       DO 20 J=1,PTETIQ
         IF(NUETIQ(J).EQ.I) GOTO 30
   20  CONTINUE
       NOMFIC=' '
       INQUIRE (UNIT=I,OPENED=OP,NAME=NOMFIC,FORM=FMT,ACCESS=ACC
     +         ,IOSTAT=IO)
       IF(IO.EQ.0.AND.OP) THEN
         WRITE (IMPRIM,1035) I,NOMFIC,FMT,ACC
       ENDIF
   30 CONTINUE
      WRITE (IMPRIM,1040)
      WRITE (IMPRIM,1045)
C
C1000 FORMAT(' TRACE BACK OF OPEN FILES IN FREE FORMAT')                #GB
C1005 FORMAT(' ---------------------------------------')                #GB
C1010 FORMAT(I10,' LINE=',I10,' FILE NUMBER =',I10,' NAME =',A/)        #GB
C1015 FORMAT(' END OF TRACE BACK OF OPEN FILES' )                       #GB
C1020 FORMAT(' -------------------------------')                        #GB
C1025 FORMAT(' LIST OF OTHER OPEN FILES ' )                             #GB
C1030 FORMAT(' ------------------------')                               #GB
C1035 FORMAT(1X,I2,3(1X,A))                                             #GB
C1040 FORMAT(' END OF LIST OF OTHER OPEN FILES ')                       #GB
C1045 FORMAT(' -------------------------------' )                       #GB
C
 1000 FORMAT(' TRACE BACK DES FICHIERS OUVERTS PAR FORMAT LIBRE')       #F
 1005 FORMAT(' ------------------------------------------------')       #F
 1010 FORMAT(I10,' LIGNE=',I10,' NUMERO DU FICHIER =',I10,' NOM =',A/)  #F
 1015 FORMAT(' FIN DU TRACE BACK DES FICHIERS OUVERTS' )                #F
 1020 FORMAT(' --------------------------------------')                 #F
 1025 FORMAT(' LISTE DES AUTRE FICHIERS OUVERTS ' )                     #F
 1030 FORMAT(' ----------------------------------')                     #F
 1035 FORMAT(1X,I2,3(1X,A))                                             #F
 1040 FORMAT(' FIN DE LA LISTE DES AUTRE FICHIERS OUVERTS ')            #F
 1045 FORMAT(' -------------------------------------------' )           #F
C
      END
