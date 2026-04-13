      SUBROUTINE CLIPHD(BOOL)
      LOGICAL BOOL
C     CLIPPING HARD WARE
      include 'data_f3d.ins'
      INTEGER IBIDON(1)                  

      IF(BOOL) THEN
        CALL  PERFGN(28,MASQ,MASQ,MASQ,1,0,0,IBIDON,' ')
      ELSE
        CALL  PERFGN(28,MASQ,MASQ,MASQ,0,0,0,IBIDON,' ')
      ENDIF
      END
