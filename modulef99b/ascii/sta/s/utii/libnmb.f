      LOGICAL FUNCTION LIBNMB()
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     FORMAT LIBRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER BIDON,C*1,C1*1,MAJUSC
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
      INTEGER IINFO
      EXTERNAL IINFO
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
C     TYPVAL 0=ENTIER, 1=REEL
C
      INTEGER SIGNEX,EXP,MXEXP,N,K,I,PTB1,PTB2
      DOUBLE PRECISION X,D
      PARAMETER(MXEXP=300)
C
      LIBNMB=.FALSE.
      N=0
      X=0.D0
      EXP=0
      K=1
      SIGNEX=1
      TYPVAL = 0
      PTB1 = PTBUF
  100 CONTINUE
      C = BUF(PTB1:PTB1)
      IF(LGE(C,'0').AND.LLE(C,'9')) THEN
        LIBNMB=.TRUE.
        I=ICHAR(C)-ICHAR('0')
        GOTO (1,2,3,4) K
    1   CONTINUE
         N=N+1
         X=10*X+I
        GOTO 10
    2   CONTINUE
         D=D/10.D0
         X = X + D*I
        GOTO 10
    3   CONTINUE
         TYPVAL = 1
         K=4
    4   CONTINUE
         EXP = 10*EXP+I
        GOTO 10
   10   CONTINUE
      ELSEIF(C.EQ.'.'.AND.K.LE.1) THEN
        TYPVAL = 1
        D=1.D0
        K=2
      ELSE
        IF (LIBNMB) THEN
          C1 = MAJUSC(C)
          IF(K.LE.2.AND.(C1.EQ.'E'.OR.C1.EQ.'D')) THEN
            K = 3
            PTB2=PTB1
          ELSEIF (C.EQ.'-'.AND.K.EQ.3) THEN
            SIGNEX= -SIGNEX
          ELSEIF (C.EQ.'+'.AND.K.EQ.3) THEN
            SIGNEX=  SIGNEX
          ELSE
            GOTO 200
          ENDIF
        ELSE
          GOTO 200
        ENDIF
      ENDIF
      PTB1=PTB1+1
      IF(PTB1.LE.CARLUE) GOTO 100
  200 CONTINUE
      IF(LIBNMB) THEN
        IF(K.EQ.3) THEN
          PTBUF=PTB2 - 1
        ELSE
          PTBUF=PTB1 -1
        ENDIF
        IF(TYPVAL.EQ.0) THEN
          RVAL = X
          IF(ABS(RVAL).LT.IINFO('GRAND'))THEN
            IVAL =X
          ELSE
            IVAL =SIGN(IINFO('GRAND'),INT(SIGN(1.d0,X)))
          ENDIF
        ELSE
          RVAL =  X  *  10.D0 ** MIN(SIGNEX*EXP,MXEXP-N)
        ENDIF
      ENDIF
      END
