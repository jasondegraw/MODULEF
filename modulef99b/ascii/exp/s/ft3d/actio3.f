      SUBROUTINE ACTIO3(X1,Y1,Z1,X2,Y2,Z2)
      REAL X1,Y1,Z1,X2,Y2,Z2
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : CETTE SUBROUTINE ACTIO2 EST ECRITE PAR L'UTILISATEUR
C  ---   LES COORDONNEES (X1,Y1,Z1)(X2,Y2,Z2) SONT EN CENTIMETRES
C        ELLE RECUPERE CE QUI AURAIT ETE TRACE SANS SHUNT3
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'

      GOTO(1,2,3,4,5,6),INUHID
1     CONTINUE
C     HD1
      CALL MOV2TO(X1,Y1)
      CALL LIN2TO(X2,Y2)
      RETURN
2     CONTINUE
C     HD2
C      CALL MOV2TO(X1,Y1)
C      CALL LIN2TO(X2,Y2)
      RETURN
3     CONTINUE
C     HD3
C      CALL MOV2TO(X1,Y1)
C      CALL LIN2TO(X2,Y2)
      RETURN
4     CONTINUE
C     HD4
      RETURN
5     CONTINUE
C     HD5
C      CALL LINHD5(X1,Y1,Z1,X2,Y2,Z2)
      RETURN
6     CONTINUE
C     CONTOURAGE 1  CT1
C      CALL CT1(X1,Y1,X2,Y2)
      RETURN
      END
