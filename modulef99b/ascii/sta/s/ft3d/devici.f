      SUBROUTINE DEVICI(II,IPARAM)
      INTEGER IPARAM(*),II
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3IN+
C  BUT :    DEFINIE LE DEVICE D'ENTREE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      REAL BIDON(2)
      INTEGER IBID(2),I
      CHARACTER*72 CPARAM

      IDEVIN=ABS(II)
      IF(II.LT.0)THEN
       CALL ITRCTG(-3,BIDON,BIDON,BIDON,0,IPARAM,0,CPARAM)
      ENDIF
      CALL ITRCTG(1,BIDON,BIDON,BIDON,IDEVIN,IPARAM,IBID,' ')
      CALL ITRCTG(8,ONTOI,BIDON,BIDON,IBID(1),IBID,IBID,' ')
      DO 1 I=1,4
1     WITHNI(I)=ONTOI(I)
      END
