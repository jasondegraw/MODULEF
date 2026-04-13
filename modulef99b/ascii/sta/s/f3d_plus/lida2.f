C-----------------------------------------------------------------------
      SUBROUTINE LIDA2(IKEY,IBUF,N,IRES)
      INTEGER IKEY(4),IBUF(N),IRES,N,IADR
C
C     LIT N INTEGER DE IKEY
C
      CALL GSTDA2(5,IKEY,N,IADR,IBUF,IRES)
      RETURN
      END
