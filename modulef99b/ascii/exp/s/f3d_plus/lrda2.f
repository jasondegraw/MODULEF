C-----------------------------------------------------------------------
      SUBROUTINE LRDA2(IKEY,BUF,N,IRES)
      INTEGER IKEY(4),N,IRES,IADR
      REAL BUF(N)
C
C     LIT N REAL DE IKEY (32 BITS)
C
      CALL GSTDA2(5,IKEY,N,IADR,BUF,IRES)
      RETURN
      END
