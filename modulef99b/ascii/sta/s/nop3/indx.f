      SUBROUTINE INDX(MU,IK,J,INDIK,II)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP INDX
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     UTILITAIRE UTILISE POUR LA RECONNAISSANCE D UN ELEMENT FRONTIERE
C     II=0 ==> ELEMENT INTERIEUR
C ......................................................................
      DIMENSION MU(IK,*),INDIK(*)
      I1=MU(1,J)
      I2=MU(2,J)
      I3=MU(3,J)
      I4=MU(4,J)
      II=INDIK(I1)+INDIK(I2)+INDIK(I3)+INDIK(I4)
      IF(IK.EQ.4) RETURN
      I5=MU(5,J)
      I6=MU(6,J)
      II=II+INDIK(I5)+INDIK(I6)
      IF(IK.EQ.6) RETURN
      I7=MU(7,J)
      I8=MU(8,J)
      II=II+INDIK(I7)+INDIK(I8)
      END
