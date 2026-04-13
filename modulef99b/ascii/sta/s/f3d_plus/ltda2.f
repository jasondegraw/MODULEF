C-----------------------------------------------------------------------
      SUBROUTINE LTDA2(IKEY,TEXT,N,IRES)
      INTEGER IKEY(4),IRES,N,IADR,NB
      CHARACTER*(*) TEXT
      INTEGER TXTBUF(132)
C
C     LIT TEXT DE N CARACTERES DE IKEY (32 BITS)
C
      IF(N.LE.0)RETURN
      CALL GSTDA2(5,IKEY,N,IADR,TXTBUF,IRES)
      DO 1 I=1,MIN(N,132)
1     TEXT(I:I)=CHAR(TXTBUF(I))
      RETURN
      END
