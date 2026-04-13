      SUBROUTINE BIP (N)
C ======================================================================
C
C BUT : FAIRE BIP
C ----- *** VERSION VAX ***
C
C PARAMETRES D'ENTREE : N nombre de bips
C ---------------------
C
C AUTEUR :   SOCIETE SIMULOG
C --------   Les Quadrants
C            3, avenue du Centre
C            78182  Saint Quentin en Yvelines
C
C            tel : (1) 30.64.49.79
C
C ======================================== ( PRODUIT SIMULOG ) =========
C
      REAL RK
      DO 10 I=1,N
         TYPE '(1X,A1)',CHAR(7)
         RK = 0.
         DO 5 J=1,10000
           RK = RK + 1.
           RK = RK +COS(RK+1)
    5 CONTINUE
   10 CONTINUE
      END
      DO 10 I=1,N
         TYPE '(1X,A1)',CHAR(7)
   10 CONTINUE
C
      END
