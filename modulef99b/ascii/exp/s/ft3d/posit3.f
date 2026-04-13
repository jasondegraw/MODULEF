      SUBROUTINE POSIT3(XIN,YIN,ZIN,XOUT,YOUT)
      REAL XIN,YIN,ZIN,XOUT,YOUT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT :  COORDONNEES EN CENTIMETRES
C  ---    EN ENTREE XIN,YIN,ZIN
C                XIN,YIN,ZIN=ESPACE UTILISATEUR
C         EN SORTIE XOUT,YOUT
C                XOUT,YOUT  =HOMOLOGUES EN CENTIMETRES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'

      REAL Q1(4)

      Q1(1)=XIN
      Q1(2)=YIN
      Q1(3)=ZIN
      Q1(4)=1.
      IF(FPERS)THEN
        CALL TRSFO1(Q1,M2)
        Q1(1)=Q1(1)/(-Q1(3))
        Q1(2)=Q1(2)/(-Q1(3))
        CALL TRSFO1(Q1,M1)
      ELSE
        CALL TRSFO1(Q1,M1)
      ENDIF
      XOUT=Q1(1)
      YOUT=Q1(2)
      END
