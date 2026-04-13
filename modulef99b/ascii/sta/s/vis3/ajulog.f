      SUBROUTINE AJULOG(V1,V2)
C --------------------------------------------------------------
C V1 ET V2 =LOG DES BORNES AXE
C POUR LA GRADUATION IL FAUT DES VALEURS ENTIERES
C
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      IF(V1)10,25,12
   12 X=V1*1.0001
      I=X
      V1=I
      GOTO 25
   10 X=V1-.999
      I=X
      V1=I
   25 CONTINUE
      IF(V2)20,26,22
   22 X=V2+.999
      I=X
      V2=I
      GOTO 26
   20 I=V2
      V2=I
   26 CONTINUE
      END
