      REAL FUNCTION COSANG(XA,YA,XB,YB,XC,YC)

C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RETOURNE LE COSINUS DE L'ANGLE (AB,AC).
C ---
C IN :
C --
C XA,YA,XB,YB,XC,YC : COORDONNEES DES POINTS A,B,C.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : E. SEVENO - INRIA 1992
C ......................................................................

      REAL XA,YA,XB,YB,XC,YC
      REAL PRONOR
                 
      PRONOR = SQRT( ((XB-XA)*(XB-XA) + (YB-YA)*(YB-YA))
     *             * ((XC-XA)*(XC-XA) + (YC-YA)*(YC-YA)) )
      IF (PRONOR .GT. 0.0) THEN
        COSANG = ((XB-XA)*(XC-XA) + (YB-YA)*(YC-YA)) / PRONOR
      ELSE
        WRITE(*,*) 'ERREUR (COSANG) : 2 POINTS CONFONDUS ! ',
     +             XA,YA,XB,YB,XC,YC,PRONOR 
      ENDIF
      END

