      SUBROUTINE CTEINI(M,MD,XD)
C ...................................................................
C     BUT : INITIALISER LE COMMON DONTAE
C ...................................................................
      DIMENSION MD(*),XD(*)
      COMMON/DONTAE/NNOD,NPOIN,NGAUSS
C
      LDATA  = MD(1)
      NGAUSS = MD(LDATA+1)
      NPOIN  = MD(LDATA)
      NNOD   = MD(7)
      END
