      SUBROUTINE LIBSCN(TYPE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     FORMAT LIBRE
C
C     RENVOIE DANS TYPE LE NUMERO DU TERMINAL TROUVE
C     TYPE=VALEUR DU CARACTERE SI SPECIAL
C     TYPE=300 SI NOMBRE, TYPVAL=(0=ENTIER,1=REEL),(IVAL,RVAL)
C     TYPE=400 SI IDENT, (IDENT=CHAINE CARAC),(SIZDEN=NB CARAC)
C     TYPE=500 SI STRING
C     IDENT =  CHARACTER*256
C     TYPE=VALEUR DU MOT CLE  (TYPVAL=TYPE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      SAVE
      INTEGER TYPE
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
      CHARACTER IDENT*256,TIDENT(256)*1
      EQUIVALENCE (IDENT,TIDENT)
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
      EXTERNAL LIBNMB,LIBHCD
      INTEGER LIBHCD
      LOGICAL LIBNMB
C
      INTEGER PTCLES
C
      INTEGER H,I,J,K,L,NF4,PTB1
C -----------------------------------------------------------
C     DEFINITION DES 2 CARACTERES D'ESCAPE DU FORMAT LIBRE
C -----------------------------------------------------------
      CHARACTER*1 ESCOLD,ESCNEW
      PARAMETER (ESCOLD='%',ESCNEW='!')
C -----------------------------------------------------------
      INTEGER LECTEU,IMPRIM,INTERA,NFNEWS,NFSAUV,PADUNI(27)
      COMMON /UNITES/ LECTEU,IMPRIM,INTERA,NFNEWS,NFSAUV,PADUNI
C
      INTEGER HC(0:255)
      LOGICAL UNEFOI
      INTEGER NBCLES,NBSPC
      PARAMETER (NBCLES=  88,NBSPC=12)
      CHARACTER SPECIA*12
      INTEGER VALSPC(12)
      INTEGER ADR(  88),NBC(  88),VAL(  88),CHC(88)
      CHARACTER*1 CLES( 448)
      DATA SPECIA /'? .=+-*/|(),'/
      DATA (VALSPC(I),I=   1,  12)  /  63,  32,  46,  61,  43,  45,  42
     +,  47, 124,  40,  41,  44
     +   /
      DATA (   ADR(I),I=   1,  88)  /   1,   2,   3,   8,  12,  18,  28
     +,  32,  39,  45,  49,  55,  59,  68,  79,  88,  97, 108, 116, 125
     +, 133, 134, 135, 136, 137, 138, 139, 140, 141, 142, 143, 146, 149
     +, 152, 156, 161, 164, 167, 172, 176, 179, 182, 186, 189, 193, 197
     +, 201, 203, 208, 222, 231, 233, 238, 252, 261, 264, 267, 270, 274
     +, 279, 282, 285, 290, 294, 297, 300, 304, 307, 311, 315, 319, 324
     +, 328, 334, 338, 345, 351, 355, 361, 365, 374, 385, 394, 403, 412
     +, 422, 430, 441
     +   /
      DATA (   NBC(I),I=   1,  88)  /   1,   1,   5,   4,   6,  10,   4
     +,   7,   6,   4,   6,   4,   9,  11,   9,   9,  11,   8,   9,   8
     +,   1,   1,   1,   1,   1,   1,   1,   1,   1,   1,   3,   3,   3
     +,   4,   5,   3,   3,   5,   4,   3,   3,   4,   3,   4,   4,   4
     +,   2,   5,  14,   9,   2,   5,  14,   9,   3,   3,   3,   4,   5
     +,   3,   3,   5,   4,   3,   3,   4,   3,   4,   4,   4,   5,   4
     +,   6,   4,   7,   6,   4,   6,   4,   9,  11,   9,   9,   9,  10
     +,   8,  11,   8
     +   /
      DATA (   VAL(I),I=   1,  88)  /  63,  32,5001,5002,5003,5015,5004
     +,5005,5006,5007,5008,5009,5010,5011,5012,5013,5017,5018,5014,5016
     +,  46,  61,  43,  45,  42,  47, 124,  40,  41,  44, 501, 502, 503
     +, 504, 505, 506, 507, 508, 509, 510, 511, 512, 513, 514, 515, 516
     +, 990, 991, 992, 993, 990, 991, 992, 993, 501, 502, 503, 504, 505
     +, 506, 507, 508, 509, 510, 511, 512, 513, 514, 515, 516,5001,5002
     +,5003,5004,5005,5006,5007,5008,5009,5010,5011,5012,5013,5014,5015
     +,5016,5017,5018
     +   /
      DATA (  CLES(I),I=   1, 228)  /'?',' ','T','R','A','C','E'
     +,'L','I','R','E','E','C','R','I','R','E','I','M','P'
     +,'R','I','M','A','N','T','E','I','D','E','M','N','O'
     +,'T','R','A','C','E','R','E','T','O','U','R','E','C'
     +,'H','O','N','O','E','C','H','O','D','U','M','P','S'
     +,'O','U','F','F','L','E','U','R','N','O','S','O','U'
     +,'F','F','L','E','U','R','T','R','A','C','E','B','A'
     +,'C','K','A','D','R','E','S','S','A','G','E','N','O'
     +,'A','D','R','E','S','S','A','G','E','D','E','B','U'
     +,'G','I','N','G','B','A','V','A','R','D','A','G','E'
     +,'T','E','R','M','I','N','A','L','.','=','+','-','*'
     +,'/','|','(',')',',','S','I','N','C','O','S','T','A'
     +,'N','A','T','A','N','A','T','A','N','2','E','X','P'
     +,'L','O','G','L','O','G','1','0','S','Q','R','T','M'
     +,'O','D','A','B','S','S','I','G','N','I','N','T','N'
     +,'I','N','T','A','S','I','N','A','C','O','S','P','I'
     +,'B','A','T','C','H','A','L','P','H','A','N','U','M'
     +,'E','R','I','Q','U','E','G','R','A','P','H','I','Q'
     +   /
      DATA (  CLES(I),I= 229, 448)  /'U','E','P','I','B','A','T'
     +,'C','H','A','L','P','H','A','N','U','M','E','R','I'
     +,'Q','U','E','G','R','A','P','H','I','Q','U','E','S'
     +,'I','N','C','O','S','T','A','N','A','T','A','N','A'
     +,'T','A','N','2','E','X','P','L','O','G','L','O','G'
     +,'1','0','S','Q','R','T','M','O','D','A','B','S','S'
     +,'I','G','N','I','N','T','N','I','N','T','A','S','I'
     +,'N','A','C','O','S','T','R','A','C','E','L','I','R'
     +,'E','E','C','R','I','R','E','I','D','E','M','N','O'
     +,'T','R','A','C','E','R','E','T','O','U','R','E','C'
     +,'H','O','N','O','E','C','H','O','D','U','M','P','S'
     +,'O','U','F','F','L','E','U','R','N','O','S','O','U'
     +,'F','F','L','E','U','R','T','R','A','C','E','B','A'
     +,'C','K','A','D','R','E','S','S','A','G','E','B','A'
     +,'V','A','R','D','A','G','E','I','M','P','R','I','M'
     +,'A','N','T','E','T','E','R','M','I','N','A','L','N'
     +,'O','A','D','R','E','S','S','A','G','E','D','E','B'
     +,'U','G','I','N','G'
     +   /
C
      DATA UNEFOI/.TRUE./
      DATA HC/256*0/
      IF(UNEFOI) THEN
        UNEFOI = .FALSE.
        DO 1 I=1,NBCLES
         H=LIBHCD(CLES(ADR(I)),NBC(I))
         CHC(I)=HC(H)
    1    HC(H)=I
      ENDIF
      IF(INISCN.EQ.0)THEN
        CARLUE = 0
        PTBUF = 1
C       FIN DE L'INITIALISATION
      ENDIF
C
    2 CONTINUE
      PTBUF=PTBUF+1
      PTB1 = PTBUF
      IF(PTBUF.EQ.CARLUE+1)THEN
C ----------------------------------------------------------------------
C       NEW_LINE
C ----------------------------------------------------------------------
        TYPE=10
      ELSEIF(PTBUF.GT.CARLUE+1)THEN
C ----------------------------------------------------------------------
C       NOUVELLE CARTE
C ----------------------------------------------------------------------
    3   CONTINUE
        PTBUF=0
        INISCN=INISCN+1
        READ(NUETIQ(PTETIQ),'(A72)',END=7) BUF(1:72)
        LGNETI(PTETIQ)=LGNETI(PTETIQ)+1
        DO 4 I=72,1,-1
         IF(BUF(I:I).NE.' ') GOTO 5
    4   CONTINUE
        IF(KKMODE.EQ.1) THEN
C         MODE OU  CR => !IDEM
          BUF=ESCNEW//'IDEM'
          I=5
          GOTO 5
        ENDIF
        IF(TRACE.NE.0.AND.NUETIQ(PTETIQ).EQ.NUETIQ(1))
     +           WRITE (TRACE,'(A)') ' '
        CARLUE=0
        GOTO 3
    5   CONTINUE
        CARLUE=I+1
        DO 6 I=1,72
    6    IBUF(I)=BUF(I:I)
        IBUF(73)=' '
        IF(TRACE.NE.0.AND.NUETIQ(PTETIQ).EQ.NUETIQ(1))THEN
C         TRACE SI LECTURE INITIAL
          WRITE (TRACE,'(A)') BUF(1:CARLUE)
        ENDIF
        IF(ECHO)THEN
          WRITE(IMPRIM,'(1X,I2,'','',I4,'' :'',A)')PTETIQ,LGNETI(PTETIQ)
     +          ,BUF(1:CARLUE)
        ENDIF
C       SI -- EN DEBUT DE LIGNE: LIGNE COMMENTAIRE
        IF(BUF(1:2).EQ.'--')GOTO 3
        GOTO 2
    7   CONTINUE
C ----------------------------------------------------------------------
C       FIN DE FICHIER
C ----------------------------------------------------------------------
        IF(PTETIQ.LE.1) THEN
          WRITE (IMPRIM, *)'FATAL ERROR :FIN DE FICHIER SUR SDT INPUT'
          STOP 'SUBROUTINE LIBSCN'
        ENDIF
        CLOSE (NUETIQ(PTETIQ))
        PTETIQ=PTETIQ-1
        GOTO 3
C
      ELSE IF(IBUF(PTBUF).EQ.'''')THEN
C ----------------------------------------------------------------------
C        'CARACTERES'
C ----------------------------------------------------------------------
        SIZDEN=0
    8   CONTINUE
        IF(PTBUF.LT.CARLUE)THEN
          PTBUF=PTBUF+1
          IF(IBUF(PTBUF).NE.'''')THEN
C           ON BOUFFE TOUT SAUF '
            SIZDEN=SIZDEN+1
            IDENT(SIZDEN:SIZDEN)=IBUF(PTBUF)
            GOTO 8
          ELSEIF(PTBUF.LT.CARLUE) THEN
C           ON TESTE SI ON A ''
            IF(IBUF(PTBUF+1).EQ.'''')THEN
              SIZDEN=SIZDEN+1
              IDENT(SIZDEN:SIZDEN)=IBUF(PTBUF)
              PTBUF=PTBUF+1
              GOTO 8
            ENDIF
          ENDIF
C         LA CHAINE EST DANS IDENT ET A SIZDEN CARACTERES
          IF(SIZDEN.EQ.0) THEN
            SIZDEN=1
            IDENT=' '
          ENDIF
          IDENT(SIZDEN+1:)=' '
          TYPE=500
        ELSE
           WRITE (IMPRIM,*)' ERREUR SCAN CHAINE A CHEVAL SUR 2 CARTES'
           IF(NUETIQ(PTETIQ).EQ.NUETIQ(1))THEN
             WRITE (IMPRIM,*)'  RETAPEZ! '
           ELSE
             WRITE (IMPRIM,*)' FATAL ERROR FORMAT LIBRE DANS :LIBSCN '
             CALL LIBTBK (IMPRIM)
             STOP 'FATAL ERROR LIBSCN FORMAT LIBRE '
           ENDIF
           PTBUF=CARLUE+1
           GOTO 2
        ENDIF
      ELSEIF(LIBNMB())THEN
C ----------------------------------------------------------------------
C        NOMBRE
C ----------------------------------------------------------------------
        TYPE=300
        IDENT=BUF(PTB1:PTBUF)
        SIZDEN=PTBUF-PTB1+1
      ELSEIF((LGE(IBUF(PTBUF),'A').AND.LLE(IBUF(PTBUF),'Z')).OR.
     +       (LGE(IBUF(PTBUF),'A').AND.LLE(IBUF(PTBUF),'Z')).OR.
     +        IBUF(PTBUF).EQ.'_') THEN
C ----------------------------------------------------------------------
C        IDENTIFICATEUR OU MOTS CLES
C ----------------------------------------------------------------------
        SIZDEN=0
    9   CONTINUE
        IF(    (LGE(IBUF(PTBUF),'A').AND.LLE(IBUF(PTBUF),'Z'))
     +    .OR. (LGE(IBUF(PTBUF),'A').AND.LLE(IBUF(PTBUF),'Z'))
     +    .OR. (LGE(IBUF(PTBUF),'0').AND.LLE(IBUF(PTBUF),'9'))
     +    .OR.  IBUF(PTBUF).EQ.'_'     ) THEN
          SIZDEN=SIZDEN+1
          IDENT(SIZDEN:SIZDEN)=IBUF(PTBUF)
          PTBUF=PTBUF+1
          IF(PTBUF.LE.CARLUE) GOTO 9
        ENDIF
C       FIN DE L'IDENT IL EST DANS IDENT ET A SIZDEN CARACS
        PTBUF=PTBUF-1
        IDENT(SIZDEN+1:)=' '
C
C       TESTE SI MOT CLES
C       -----------------
        H = HC(LIBHCD(TIDENT,SIZDEN))
   10   CONTINUE
        IF(H.NE.0) THEN
          IF(NBC(H).NE.SIZDEN) THEN
            H = CHC(H)
            GOTO 10
          ENDIF
          L=ADR(H)
          DO 11 J=1,NBC(H)
            IF(CLES(L).NE.IDENT(J:J)) THEN
              H = CHC(H)
              GOTO 10
            ENDIF
            L = L + 1
   11     CONTINUE
C         C'EST UN MOT CLEF
          TYPE = VAL(H)
        ELSE
          TYPE=400
        ENDIF
      ELSEIF(IBUF(PTBUF).EQ.' ')THEN
C ----------------------------------------------------------------------
C        BLANCS
C ----------------------------------------------------------------------
       TYPE = 32
   12  CONTINUE
        IF(PTBUF.LT.CARLUE)THEN
          IF(IBUF(PTBUF+1).EQ.' ')THEN
             PTBUF=PTBUF+1
             GOTO 12
          ENDIF
        ELSE
          TYPE=10
          PTBUF=CARLUE+1
        ENDIF
      ELSEIF(IBUF(PTBUF).EQ.'*')THEN
C ----------------------------------------------------------------------
C       *   OU **
C ----------------------------------------------------------------------
        TYPE = 42
        SIZDEN = 1
        IDENT = IBUF(PTBUF)
        IF(PTBUF+1.LE.CARLUE) THEN
          IF(IBUF(PTBUF+1).EQ.'*') THEN
            PTBUF=PTBUF+1
            SIZDEN = 2
            IDENT(2:2) = IBUF(PTBUF)
            TYPE = 124
          ENDIF
        ENDIF
      ELSEIF(IBUF(PTBUF).EQ.'/')THEN
C ----------------------------------------------------------------------
C       /   OU //
C ----------------------------------------------------------------------
        TYPE = 47
        SIZDEN = 1
        IDENT = IBUF(PTBUF)
        IF(PTBUF+1.LE.CARLUE) THEN
          IF(IBUF(PTBUF+1).EQ.'/') THEN
            PTBUF=PTBUF+1
            SIZDEN = 2
            IDENT(2:2) = IBUF(PTBUF)
            TYPE = 257
          ENDIF
        ENDIF
      ELSEIF(IBUF(PTBUF).EQ.'-')THEN
C ----------------------------------------------------------------------
C       -   OU  -- COMMENTAIRE
C ----------------------------------------------------------------------
        TYPE = 45
        IF(PTBUF+1.LE.CARLUE) THEN
          IF(IBUF(PTBUF+1).EQ.'-') THEN
C           -- DEBUT DE COMMENTAIRE FIN DE LIGNE
            PTBUF=CARLUE+1
            TYPE=10
          ENDIF
        ENDIF
        IF(TYPE.EQ. 45) THEN
          SIZDEN = 1
          IDENT = IBUF(PTBUF)
        ENDIF
      ELSEIF(IBUF(PTBUF).EQ.'$') THEN
C ----------------------------------------------------------------------
C       $  COMMENTAIRE
C ----------------------------------------------------------------------
        DO 13 I=PTBUF+1,CARLUE
         IF(IBUF(I).EQ.'$') THEN
          PTBUF=I
          TYPE = 32
          TYPVAL = TYPE
          RETURN
         ENDIF
   13   CONTINUE
        TYPE = 10
        PTBUF = CARLUE+1
      ELSEIF(IBUF(PTBUF).EQ.ESCOLD) THEN
        TYPE =1
        SIZDEN = 1
        IDENT = IBUF(PTBUF)
      ELSEIF(IBUF(PTBUF).EQ.ESCNEW) THEN
        TYPE =2
        SIZDEN = 1
        IDENT = IBUF(PTBUF)
      ELSE
C ----------------------------------------------------------------------
C      TESTE SI C'EST UN CARACTERE SPECIAL
C ----------------------------------------------------------------------
        SIZDEN = 1
        IDENT = IBUF(PTBUF)
        DO 14 I=1,NBSPC
         IF(IBUF(PTBUF).EQ.SPECIA(I:I))THEN
          TYPE=VALSPC(I)
          TYPVAL = TYPE
          RETURN
         ENDIF
   14   CONTINUE
C ----------------------------------------------------------------------
C       CARACTERE INCONNU
C ----------------------------------------------------------------------
        TYPE = 500
      ENDIF
      TYPVAL = TYPE
      END
