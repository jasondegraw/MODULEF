      SUBROUTINE SIGEL2(NDIM,CORSO,VN)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: CALCULER LE VECTEUR VN NORMAL UNITAIRE A LA
C ---  FACE (ARETE) DONT LES COORDONNEES DES SOMMETS
C      SONT DONNEES DANS LE TABLEAU CORSO
C      SOUS-PROGRAMME APPELLE PAR SIGELA.
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J.M. VIANO REY.SANTIAGO DE COMPOSTELA.1984
C .........................................................
      DOUBLE PRECISION VN,DELT,V31,V21,X12,Y21
      DIMENSION CORSO(*),VN(*),V31(3),V21(3)
      IF ( NDIM .EQ. 2 ) THEN
C
C  CAS BIDIMENSIONNEL
C  ------------------
      X12 = DBLE(CORSO(1))-DBLE(CORSO(3))
      Y21 = DBLE(CORSO(4))-DBLE(CORSO(2))
      DELT= DSQRT(X12*X12+Y21*Y21)
      VN(1) = Y21/DELT
      VN(2) = X12/DELT
      RETURN
      ELSE IF ( NDIM .EQ. 3 ) THEN
C
C  CAS TRIDIMENSIONNEL
C  -------------------
      DO 3 K = 1,3
         V21(K) = DBLE(CORSO(3+K))-DBLE(CORSO(K))
         V31(K) = DBLE(CORSO(6+K))-DBLE(CORSO(K))
    3 CONTINUE
C
      VN(1) = V31(2)*V21(3) - V21(2)*V31(3)
      VN(2) = V21(1)*V31(3) - V31(1)*V21(3)
      VN(3) = V31(1)*V21(2) - V21(1)*V31(2)
C
      DELT  = DSQRT(VN(1)**2+VN(2)**2+VN(3)**2)
      DO 4 K =1,3
         VN(K) = VN(K)/DELT
    4 CONTINUE
      RETURN
      END IF
      END
