C-----------------------------------------------------------------------
      SUBROUTINE EIDA2(IKEY,IBUF,N,IRES)
      INTEGER IKEY(4),IBUF(N),IRES,N,IADR
C
C     ECRIT N INTEGER DE IKEY
C
      CALL GSTDA2(6,IKEY,N,IADR,IBUF,IRES)
      RETURN
      END
