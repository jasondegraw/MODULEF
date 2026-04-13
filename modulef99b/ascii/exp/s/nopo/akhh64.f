      INTEGER FUNCTION AKHH64(A,B)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  AKHH64 (I,J) EST UN ENTIER QUI VAUT -1 SI CLE(I) < CLE(J) ,
C  ---                                  0 SI CLE(I) = CLE(J) ,
C                                      +1 SI CLE(I) > CLE(J) ,
C     CLE(I) REPRESANTANT L'ELEMENT DE RANG I DU TABLEAU A TRIER .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : NGAMBY LEOPOLD ROGER ,LABO.ANA-NUMERIQUE PARIS 6
C  ...................................................................
      IF(A-B)10,20,30
   10 AKHH64=-1
      GO TO 40
   20 AKHH64=0
      GO TO 40
   30 AKHH64=1
   40 RETURN
      END
