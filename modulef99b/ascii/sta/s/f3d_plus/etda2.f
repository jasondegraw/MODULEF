C-----------------------------------------------------------------------
      SUBROUTINE ETDA2(IKEY,TEXT,N,IRES)
      INTEGER IKEY(4),IRES,N,IADR,NB
      CHARACTER*(*) TEXT
      INTEGER TXTBUF(132)
C
C     ECRIT TEXT DE N CARACTERES DE IKEY (32 BITS)
C
      DO 1 I=1,MIN(N,132)
1     TXTBUF(I)=ICHAR(TEXT(I:I))
      CALL GSTDA2(6,IKEY,NB,IADR,TXTBUF,IRES)
      RETURN
      END
