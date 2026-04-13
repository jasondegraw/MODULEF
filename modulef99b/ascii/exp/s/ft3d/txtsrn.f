      SUBROUTINE TXTSRN(ICH,NB,X,Y)
      CHARACTER *(*)ICH
      REAL V1(2),X,Y
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : TRACE EN X Y LA CHAINE ICH DE NB CARACTERES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
      INTEGER ROUGE,VERT
      PARAMETER(ROUGE=4,VERT=2)
C
      INTEGER IBID(2),NB
      REAL BIDON(3)
C
      V1(1)=X
      V1(2)=Y
      IF(FSTERE)THEN
        CALL LIGH3(-1,ROUGE,-1)
        CALL PERFGN(5,V1,V1,BIDON,NB,0,0,IBID,ICH)
        CALL LIGH3(-1,VERT,-1)
        CALL PERFGN(5,V1,V1,BIDON,NB,0,0,IBID,ICH)
      ELSE
        CALL PERFGN(5,V1,V1,BIDON,NB,0,0,IBID,ICH)
      ENDIF
      END
