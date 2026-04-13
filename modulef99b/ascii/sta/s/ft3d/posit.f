      SUBROUTINE POSIT(XIN,YIN,XOUT,YOUT,I)
      REAL XIN,YIN,XOUT,YOUT
      INTEGER I
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT :  COORDONNEES EN CENTIMETRES
C  ---    EN ENTREE XIN,YIN
C         EN SORTIE XOUT,YOUT
C         SI I=0        XIN,YIN=ESPACE UTILISATEUR
C                       XOUT,YOUT=HOMOLOGUES EN CENTIMETRES
C         SI I=1        XIN,YIN=EN CENTIMETRES
C                       XOUT,YOUT=HOMOLOGUES DANS ESPACE UTILISATEUR
C         SI I=2        XOUT,YOUT POINT COURANT ESPACE UTILISATEUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      include 'data_f3d.ins'
C
      GOTO(10,11,12),I+1 

10     CONTINUE
C     PASSE ESPACE UTILISATEUR (MM) ----> ECRAN (CM)
      XOUT=MATSCE(1,1)*XIN+MATSCE(1,4)
      YOUT=MATSCE(2,2)*YIN+MATSCE(2,4)
      RETURN

11    CONTINUE
C     PASSE ECRAN (CM)  ----->  ESPACE UTILISATEUR (MM)
      IF(MATSCE(1,1).NE.0.)THEN
        XOUT=(XIN-ONTO(1))/MATSCE(1,1)+WITHN(1)
      ELSE
        XOUT=(XIN-ONTO(1))+WITHN(1)
      ENDIF
      IF(MATSCE(2,2).NE.0.)THEN
        YOUT=(YIN-ONTO(3))/MATSCE(2,2)+WITHN(3)
      ELSE
        YOUT=(YIN-ONTO(3))+WITHN(3)
      ENDIF
      RETURN 

12     CONTINUE
C     POINT COURANT ESPACE UTILISATEUR
      XOUT=PLAST2(1)
      YOUT=PLAST2(2)
      END
