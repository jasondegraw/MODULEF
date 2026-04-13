      SUBROUTINE LINSRN(X1,Y1,X2,Y2)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : TRACE LE SEGMENT X,Y1 X,Y2
C  ---   COORDONNEES EN CENTIMETRES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      REAL V1(2),V2(2),X1,X2,Y1,Y2
      INTEGER ROUGE,VERT
      PARAMETER(ROUGE=4,VERT=2)
C
      INTEGER IBID(1)
      REAL BIDON(3)
C
      V1(1)=X1
      V1(2)=Y1
      V2(1)=X2
      V2(2)=Y2
      IF(FSTERE)THEN
        CALL LIGH3(-1,ROUGE,-1)
        CALL PERFGN(4,V1,V2,BIDON,0,0,0,IBID,' ')
        CALL LIGH3(-1,VERT,-1)
        CALL PERFGN(4,V1,V2,BIDON,0,0,0,IBID,' ')
      ELSE
        CALL PERFGN(4,V1,V2,BIDON,0,0,0,IBID,' ')
      ENDIF
      END
