      SUBROUTINE TABLSD (M,NOMSD,IADRLG)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C  ...................................................................
      CHARACTER*(*) NOMSD
      CHARACTER*4 NOM,CHAR4
      DIMENSION IADRLG(3,*),M(*)
30001 FORMAT(' %% WARNING TABLSD : LA S.D. ',A4,' N''EXISTE PAS ')
20001 FORMAT(' %% WARNING TABLSD : LA S.D. ',A4,' N''EXISTE PAS ,',
     +  'C''EST UN TABLEAU : '/
     +  '    LONGUEUR ',I9,' TYPE ',I4,' ADRESSE ',I9/)
      IMPRIM = IINFO('IMPRIMANTE')
C
      CALL TROUVE(ITYPE,NOMSD,IASD,LGSD,NUMC,M)
      IF(IASD.EQ.0) GOTO 30000
      IF(ITYPE .NE.0) GOTO 20000
      II=IASD+1
      DO 10 I=1,M(IASD)
         CALL INTCHA(M(II+1),NOM,NBC)
         CALL TROUVE(ITYPE,NOM,IADRES,LG,NUMC,M)
         IADRLG(1,I)=ICHAR4(NOM(:NBC))
         IADRLG(2,I)=IADRES
         IADRLG(3,I)=LG
         II=M(II)+IASD
   10 CONTINUE
      RETURN
30000 CONTINUE
      WRITE(IMPRIM,30001) NOMSD
      RETURN
20000 CONTINUE
      WRITE(IMPRIM,20001) NOMSD,LGSD,ITYPE,IASD
      END
