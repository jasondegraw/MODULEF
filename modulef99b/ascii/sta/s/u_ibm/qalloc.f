      SUBROUTINE QALLOC(FILE,RECFM,RECL,NRECS,NBLOKS,CMSRC)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     QUERY FOR FILE ALLOCATION.
C     RETURN FOR <FILE> THE RECORD FORMAT, RECORD LENGTH,
C     NUMBER OF RECORDS , NUMBER OF BLOKS.
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : G. SERIANI - OGS - TRIESTE (ITALY)  SEPTEMBER 1987
C VERSION FOR:    IBM - VM/CMS
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      IMPLICIT INTEGER (A-Z)
      CHARACTER*(*) FILE, RECFM
      CHARACTER*20  CMSFID,CAR*1
*
      RECFM = ' '
      RECL  = 0
      NRECS = 0
      NBLOKS= 0
      CALL CMSCMD('LISTFILE '//CMSFID(FILE)//' (STACK ALLOC',
     .            CMSRC,NSTACK)
      IF(CMSRC.EQ.0) THEN
         READ(IINFO('CONSOLE'),'(21X,A4,2X,I6,I11,I11)')
     .                          RECFM,RECL,NRECS,NBLOKS
         ENDIF
*
*     READ STACK TO ENSURE STACK PURGED
      DO 100,I=NSTACK-1,1,-1
         READ(IINFO('CONSOLE'),'(A)') CAR
  100    CONTINUE
*
      RETURN
      END
