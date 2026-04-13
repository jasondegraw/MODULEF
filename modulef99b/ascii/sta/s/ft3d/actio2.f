      SUBROUTINE ACTIO2(X1,Y1,X2,Y2)
      REAL X1,X2,Y1,Y2  
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : CETTE SUBROUTINE ACTIO2 EST ECRITE PAR L'UTILISATEUR
C  ---   LES COORDONNEES (X1,Y1)(X2,Y2) SONT EN CENTIMETRES
C        ELLE RECUPERE CE QUI AURAIT ETE TRACE SANS SHUNT2
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'

      GOTO(1,2,3,4,5,6),INUHID
1     CONTINUE
C     HD1
      CALL HD1(X1,Y1,X2,Y2,.FALSE.)
      RETURN
2     CONTINUE
C     HD2
C      CALL HD2(X1,Y1,X2,Y2,.FALSE.)
      RETURN
3     CONTINUE
C     HD3
C      CALL LINHD3(X1,Y1,X2,Y2)
      RETURN
4     CONTINUE
C     HD4
      RETURN
5     CONTINUE
C     HD5
      RETURN
6     CONTINUE
C     CONTOURAGE 1  CT1
C      CALL CT1(X1,Y1,X2,Y2)
      RETURN
      END
