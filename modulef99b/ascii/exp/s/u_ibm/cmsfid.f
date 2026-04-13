      CHARACTER*20 FUNCTION CMSFID(FILEID)
*+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
*
*  CMSFID  RETURNS A CMS FORMATTED FILEID FROM A CHARACTER STRING
*  WITH NON VALID CHARACTERS EMBEDDED AS SEPARATORS.
*  FILEID      IS THE INPUT STRING
*  CMSFID      IS THE FORMATTED OUTPUT FILEID
*  FILE_TYPE   DEFAULTS TO  MEF_FILE
*  FILE_MODE   DEFAULTS TO  A
*  IF FILEID=$  THEN  FILE_NAME='MODULEF'
*  CMSFID  RETURNS A NON VALID CMS FILEID IN SUCH A WAY THAT A CMS
*  ERROR IS RETURNED IF ALL CHARACTERS IN <FILEID> ARE NON VALID.
*
*     FILEID                   CMSFID
*     ---------------          1------+-10-----+-20
*
*     $                        MODULEF  MEF_FILE A
*     ../)                     MODULEF  FILE???? A
*     AA.BDATA/ B3             AA       BDATA    B3
*     AA.BDATA.B8              AA       BDATA    B
*     DATA/BFILE               DATA     BFILE    A
*     AA87                     AA87     MEF_FILE A
*
*+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
* AUTHOR :   G. SERIANI    O.G.S. - TRIESTE (ITALY)    AUGUST 1987
*+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      IMPLICIT INTEGER (A-Z)
      CHARACTER*(*) FILEID
      LOGICAL TKNYES,DELIM
      CHARACTER FNAME*8,FTYPE*8,FMODE*2,CHAR*1,TOKEN(3)*8,ALLTKN*24
      EQUIVALENCE (FNAME,TOKEN(1)), (FTYPE,TOKEN(2)), (FMODE,TOKEN(3))
      EQUIVALENCE (ALLTKN,TOKEN)
      CHARACTER LEGAL*69,UPPERS*26,LOWERS*26,DIGITS*10,VALIDS*7
      EQUIVALENCE (UPPERS,LEGAL(1:)) , (LOWERS,LEGAL(27:))
      EQUIVALENCE (DIGITS,LEGAL(53:)), (VALIDS,LEGAL(63:))
      DATA  UPPERS /'ABCDEFGHIJKLMNOPQRSTUVWXYZ'/
      DATA  LOWERS /'abcdefghijklmnopqrstuvwxyz'/
      DATA  DIGITS /'0123456789'/
      DATA  VALIDS /'$#@+-:_'/
      ALLTKN = ' '
      JT = 0
      TKNYES=.FALSE.
      DO 100 I=1,LEN(FILEID)
         CHAR  = FILEID(I:I)
         DELIM = (INDEX(LEGAL,CHAR).EQ.0)
         IF(TKNYES) THEN
            IF(DELIM) THEN
               TKNYES=.NOT.TKNYES
               GOTO 100
            ELSE
               IC = IC + 1
               TOKEN(JT)(IC:IC) = CHAR
               GOTO 100
            ENDIF
         ELSE
            IF(DELIM) THEN
               GOTO 100
            ELSE
               JT = JT + 1
               IF(JT.EQ.4) GO TO 200
               IC = 1
               TOKEN(JT)(IC:IC) = CHAR
               TKNYES=.NOT.TKNYES
               GOTO 100
            ENDIF
         ENDIF
  100 CONTINUE
  200 TOKENS = JT
      IF(TOKENS.GE.3) THEN
         IF(INDEX(DIGITS//VALIDS,FMODE(1:1)).NE.0)  FMODE(1:1) = 'A'
         IF(INDEX(UPPERS//LOWERS//DIGITS(5:),FMODE(2:2)).NE.0)
     .                                              FMODE(2:2) = ' '
      ELSEIF(TOKENS.EQ.2) THEN
         FMODE = 'A'
      ELSEIF(TOKENS.EQ.1) THEN
         IF(FNAME.EQ.'$       ') FNAME = 'MODULEF'
         FTYPE = 'MEF_FILE'
         FMODE = 'A'
      ELSE
         FNAME = 'MODULEF'
         FTYPE = 'FILE????'
         FMODE = 'A'
      ENDIF
      CMSFID( 1: 9) = FNAME(1:7)
      CMSFID(10:18) = FTYPE
      CMSFID(19:20) = FMODE
      END
