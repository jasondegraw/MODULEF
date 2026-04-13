      SUBROUTINE COEFBP(NT,J21,ITRI,X,Y)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               DSTEER  INRIA
C ----------------------------------------------------------------------
C
C     CALCUL DES COEFFICIENTS DES FONCTIONS DE BASE DE LA PRESSION
C
      DOUBLE PRECISION AL,BE,SUR4
      DIMENSION  XA(3),YA(3),X(*),Y(*)
      DIMENSION J21(*),ITRI(6,*)
      COMMON/NSC208/ AL(3),BE(3),SUR4,NS(3)
C
C     RENSEIGNEMENTS SUR LE TRIANGLE
C
      DO 10 J=1,3
      NJ=ITRI(J,NT)
      NJ=J21(NJ)
      NS(J)=NJ
      XA(J)=X(NJ)
      YA(J)=Y(NJ)
   10 CONTINUE
C
C     CALCUL DU GRADIENT
C
      AL(1)=YA(2)-YA(3)
      AL(2)=YA(3)-YA(1)
      AL(3)=YA(1)-YA(2)
      BE(1)=XA(3)-XA(2)
      BE(2)=XA(1)-XA(3)
      BE(3)=XA(2)-XA(1)
C
      SUR4=(XA(1)*AL(1)+XA(2)*AL(2)+XA(3)*AL(3))*2.
      IF(SUR4.LE.0.) SUR4=-SUR4
      END
