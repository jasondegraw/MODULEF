      SUBROUTINE CMSFOP(UNIT,FILEID,RECFM,LRECL,XTENT,ERRC)
*+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
*
*  CMSFOP  EXECUTE A  'FILEINF'  CALL IN ORDER TO HAVE A VALID
*  FILE DEFINITION FOR AN EXTERNAL FILE  THAT MUST BE CONNECTED
*  TO AN I/O UNIT <UNIT> USING AN  OPEN STATEMENT.
*  UNIT     LOGICAL UNIT
*  FILEID   IS THE CMS FILEID FOR THE EXETERNAL FILE
*           MUST BE IN CMS FORMAT, USE  CMSFID  FUNCTION FOR THAT.
*           FILENAME(X) FILETYPE(Y) FILEMODE(Z):  /XXXXXXXX YYYYYYYY ZZ
*  RECFM    IS THE CMS RECORD FORMAT ( V, F, VB..)
*           IF ='U'--> RECFM  AND  LRECL  DEFAULTS TO THE VALUES
*           FIXED AT THE FILE CREATION
*  LRECL    IS THE RECORD LENGTH OF THE FILE
*  NBLOK    IS THE BLOCK SIZE  OF THE FILE
*  XTENT    IS THE NUMBER OF RECORDS IN THE EXTENT FOR THE FILE
*  ERRC     IS THE RETURN CODE FROM CMS
*
*+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
* AUTHOR :   G. SERIANI    O.G.S. - TRIESTE (ITALY)    FEBRUARY 1989
*+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
*
      IMPLICIT INTEGER (A-Z)
      CHARACTER*(*) FILEID,FILID*22,RECFM*4
*
*     LOGFL=IINFO('I')
      LOGFL=IINFO('STANDARD OUTPUT')
*
      NBLOCK = LRECL+4
      FILID = FILEID
      IF(FILEID(1:1).EQ.' ') FILID = '  SCRATCH  '
      IF(RECFM(1:1).EQ.'F') NBLOCK = LRECL
      IF(RECFM(1:2).EQ.'VS') THEN
         CALL FILEINF(ERRC,'RECFM',RECFM)
      ELSEIF(RECFM(1:1).EQ.'U') THEN
*        CMS DEFAULT VALUES
         LRECL = 32756
         CALL FILEINF(ERRC,'RECFM',RECFM,'LRECL',LRECL)
      ELSE
         CALL FILEINF(ERRC,'RECFM',RECFM,'LRECL',LRECL,
     .                     'BLKSIZE',NBLOCK,'MAXREC',XTENT)
      ENDIF
*
      IF(ERRC.NE.0) THEN
         WRITE(LOGFL,'(A/A,I5,A/A)')
     .      ' File   '//FILID(2:)//' - not connected -',
     .      ' return code',ERRC,' from FILEINF:'
      ELSE
         WRITE(LOGFL,'(A,I2.2)')
     .      ' File   '//FILID(2:)//'   connected to unit ',UNIT
      ENDIF
****  WRITE(*,*) 'CMSFOP> RET.CODE ',ERRC
****  WRITE(*,*) '        RECFM ',RECFM
****  WRITE(*,*) '        LRECL ',LRECL,
**** .            '   BLKSIZE ',NBLOCK,'    MAXREC ',XTENT
      RETURN
      END
