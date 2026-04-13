       subroutine getphigs(x,y,string,mouse,n)
       real x,y
       integer n
       character*1 string,mouse(n)
 
c      pour APOLLO
      include '/sys/ins/phigs.ins.ftn'
c     pour IBM6000
c      include '/usr/include/phigs.fortran'
 
      REAL POS(2),ZERO(2)
      INTEGER TYPE(2),NBRES,IX1,IY1,COUNT,PMAX,INSTRU,IX,IY,IZERO(2)
      INTEGER IUN(2)
      INTEGER WKID, TUS, FLAGS(6), VTYPE
      INTEGER CHNR, STATUS, IDUM, STAT, ITNR,CH2,LC1,LC2,LC3,LC4
      DATA ZERO/0.,0./,IZERO/0,0/,IUN/1,1/,WKID/1/,IVIEWI/1/,VTYPE/1/
      DATA LC1/1/ , LC2/2/ , LC3/3/ , LC4/4/ , CH2/2/ , TIMEOUT/0./
      DATA MLDR/1/
 
 
      CALL PERPHG(20,ZERO,ZERO,ZERO,IUN,IZERO,IZERO,IT2,' ')
 
      CALL PSLCM(WKID, LC1, PEVENT, PECHO)
      CALL PSLCM(WKID, LC2, PEVENT, PECHO)
      CALL PSLCM(WKID, LC3, PEVENT, PECHO)
      CALL PSLCM(WKID, LC4, PSAMPL, PECHO)
      CALL PSCHM(WKID, CH2, PEVENT, PECHO)
10    CONTINUE
      CALL PWAIT(TIMEOUT,IDUM, ICL, DEVNO)
      IF (IDUM .NE. WKID) GOTO 10
      IF (ICL .EQ. PNCLAS) THEN
          PRINT *,'TIMEOUT'
          GOTO 10
      ELSE IF (ICL .EQ. PLOCAT) THEN
          CALL PGTLC(IVIEWI, X, Y)
          IF (DEVNO .EQ. 1) STRING(1:1) = mouse(1)
          IF (DEVNO .EQ. 2) STRING(1:1) = mouse(2)
          IF (DEVNO .EQ. 3) STRING(1:1) = mouse(3)
      ELSE IF (ICL .EQ. PCHOIC) THEN
          STATUS = PNONE
          CALL PSMLC(WKID, LC4, IVIEWI, X, Y)
          CALL PGTCH(STAT, CHNR)
          STRING(1:1) = CHAR(CHNR)
      END IF
      CALL PSLCM(WKID, LC1, PREQU, PECHO)
      CALL PSLCM(WKID, LC2, PREQU, PECHO)
      CALL PSLCM(WKID, LC3, PREQU, PECHO)
      CALL PSLCM(WKID, LC4, PREQU, PECHO)
      CALL PSCHM(WKID, CH2, PREQU, PECHO)
301   CONTINUE
      end
