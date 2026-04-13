      SUBROUTINE ER3P1V(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  VOL,LVOL,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
C  CAS COMPLEXE: ON DOUBLE LES DEGRES DE LIBERTE ET LES DIMENSIONS
C                DES TABLEAUX
C
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE VISCOELASTIQUE DE RIGIDITE
C  ---     TETR3P1V (TETRAEDRE P1 DROIT COMPLEXE)
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE , INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL   : CODE D ISOTROPIE : -2 (ANI*) -1 (ORTHO*) 1 (ISO*)
C   NMMAST  : NOMBRE DE MOTS DE LA MATRICE
C   NTYTA   : SON TYPE
C   NINDI   : NOMBRE DE SES INDICES
C   NSTOC   : SON MODE DE STOCKAGE . ( 1 SYMETRIQUE , 0 DIAGONALE )
C   X,Y,Z   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   VOL     : TABLEAU DES DONNEES PHYSIQUES VOLUMIQUES "COMPLEXE"
C   LVOL    : SA LONGUEUR
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   AE     : MATRICE DE RIGIDITE . SYMETRIQUE
C            STOCKEE DE HAUT EN BAS ET DE GAUCHE VERS LA DROITE
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : NADIA LABED PARIS 6 1992
C ...................................................................
C
      DOUBLE PRECISION AE,VOL,DELTA,DELT,ELASR,ELASI,VOLR,VOLI, 
     &                 X21,X31,X41,Y21,Y31,Y41,Z21,Z31,Z41,
     &                 X32,X42,Y32,Y42,Z32,Z42,DED,DFINV,
     &                 DFIDP,DEDFP,DFDF
C
      DOUBLE COMPLEX   EP,EPT,RIG,E,S,EPTE,AEC
      DOUBLE PRECISION ALP1,ALP2,ALP3,ALP4,BET1,BET2,BET3,BET4,
     &                 GAM1,GAM2,GAM3,GAM4 
C
      DIMENSION AE(*),X(*),Y(*),Z(*),VOL(*),NOTEL(*),ELASR(6,6),
     &          AEC(300),EP(6,24),EPT(24,6),RIG(24,24),
     &          E(6,6),EPTE(24,6),VOLR(21),VOLI(21),ELASI(6,6)
C
      COMMON/THELA0/INDICV,IN2,IN3,INDICP,DELTA,DED(54),DFINV(3,3),
     +              DFIDP(3,4),DEDFP(3,4),DFDF(4,4),NXZ(812)
C
C 
C  MATRICE DE RIGIDITE (24,24) SYMETRIQUE, DOUBLE PRECISION
C 
C     NMAST = ((24*25)/2)*2
C 
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST  = 300*NBREMO
      NSTOC   = 1
      IF (NOCAL-1) 1,1,2
    1 CONTINUE 
C
C  INITIALISATIONS
C 
      NTYTA   = 5
      NINDI   = 1
      LVOL    = 42*NBREMO
      RETURN
    2 CONTINUE  
C             
C  CALCUL DU DETERMINANT
C
      IF (INDICV) 3,3,4
    3 CONTINUE
      IND1 =2
      IND2 =1
      IND3 =3
      IND4 =1
      IND5 =4
      IND6 =1
      CALL E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA) 
C
      INDICV =1
    4 CONTINUE
C
      IF (INDICP)5,5,8
5     CONTINUE
      INDICP = 1 
8     CONTINUE
C
C  CALCUL DE LA MATRICE D ELASTICITE  A COEF. COMPLEXES: E(6,6)
C  
      NUTEST=NOTEL(1)+3 
      GO TO (30,31,32,32),NUTEST 
C
C CAS ANISOTROPE
C     
30    CONTINUE
      DO 100 I=1,21
            VOLR(I)=VOL(2*I-1)
            VOLI(I)=VOL(2*I)  
100   CONTINUE 
      GO TO 500
C
C CAS ORTHOTROPE
C
31    CONTINUE
      DO 131 I=1,21
           VOLR(I)=0.
           VOLI(I)=0.
131   CONTINUE
      DO 132 I=1,6
           VOLR(I)=VOL(2*I-1)
           VOLI(I)=VOL(2*I)
132   CONTINUE
           VOLR(7)=VOL(13)
           VOLI(7)=VOL(14)
           VOLR(8)=VOL(15)
           VOLI(8)=VOL(16)
           VOLR(9)=VOL(17)
           VOLI(9)=VOL(18)   
      GO TO 500
C
C CAS ISOTROPE
C
32    CONTINUE 
C
      DO 133 I=1,21
           VOLR(I)=0.
           VOLI(I)=0.
133   CONTINUE
      VOLR(1)=VOL(1)
      VOLI(1)=VOL(2)
      VOLR(2)=VOL(3)
      VOLI(2)=VOL(4)   
C  
500   CONTINUE
      CALL V73ELA(VOLR,NOTEL,ELASR) 
C
      CALL V73ELA(VOLI,NOTEL,ELASI)   
C     
      DELT=6*DELTA
C
      DO 101 J=1,6
             DO 102 I=1,6 
                 E(I,J)=DCMPLX(ELASR(I,J),ELASI(I,J))/DELT   
102          CONTINUE
101   CONTINUE  
C
C  EXPRESSION DES COEF. DES 4 P1-LAGRANGE: ALP*X + BET*Y + GAM*Z + ETA
C
      X21  = DBLE(X(2)) - DBLE(X(1)) 
      Y21  = DBLE(Y(2)) - DBLE(Y(1)) 
      Z21  = DBLE(Z(2)) - DBLE(Z(1))  
      X31  = DBLE(X(3)) - DBLE(X(1)) 
      Y31  = DBLE(Y(3)) - DBLE(Y(1)) 
      Z31  = DBLE(Z(3)) - DBLE(Z(1)) 
      X41  = DBLE(X(4)) - DBLE(X(1))  
      Y41  = DBLE(Y(4)) - DBLE(Y(1)) 
      Z41  = DBLE(Z(4)) - DBLE(Z(1)) 
      X32  = DBLE(X(3)) - DBLE(X(2))
      Y32  = DBLE(Y(3)) - DBLE(Y(2)) 
      Z32  = DBLE(Z(3)) - DBLE(Z(2))
      X42  = DBLE(X(4)) - DBLE(X(2)) 
      Y42  = DBLE(Y(4)) - DBLE(Y(2))
      Z42  = DBLE(Z(4)) - DBLE(Z(2))
C
      ALP1= -( Y32*Z42-Y42*Z32)
      BET1=+(X32*Z42-X42*Z32)
      GAM1= -( X32*Y42-X42*Y32)
C
      ALP2=+(Y31*Z41-Y41*Z31)
      BET2= -( X31*Z41-X41*Z31)
      GAM2=+(X31*Y41-X41*Y31)
C 
      ALP3= -( Y21*Z41-Y41*Z21)
      BET3=+(X21*Z41-X41*Z21)
      GAM3= -( X21*Y41-X41*Y21)
C
      ALP4= +(Y21*Z31-Y31*Z21)
      BET4= -( X21*Z31-X31*Z21)
      GAM4=+(X21*Y31-X31*Y21)
C
C EXPRESSION DE LA MATRICE EP: DERIVEE DES POLY. DE BASE
C 
C
C  INITIALISATION
C
      DO 103 I=1,6
             DO 104 J=1,24
                    EP(I,J)=(0.,0.)   
104   CONTINUE
103   CONTINUE
C
      EP(1,1) = DCMPLX(ALP1,0.D0) 
      EP(2,1) = DCMPLX(0.D0,0.D0)
      EP(3,1) = DCMPLX(0.D0,0.D0)
      EP(4,1) = DCMPLX(BET1,0.D0)
      EP(5,1) = DCMPLX(0.D0,0.D0)
      EP(6,1) = DCMPLX(GAM1,0.D0)
C                                     
      EP(1,2) = DCMPLX(0.D0,ALP1) 
      EP(2,2) = DCMPLX(0.D0,0.D0)
      EP(3,2) = DCMPLX(0.D0,0.D0)
      EP(4,2) = DCMPLX(0.D0,BET1)
      EP(5,2) = DCMPLX(0.D0,0.D0)
      EP(6,2) = DCMPLX(0.D0,GAM1) 
C                               
      EP(1,3) = DCMPLX(0.D0,0.D0)
      EP(2,3) = DCMPLX(BET1,0.D0)
      EP(3,3) = DCMPLX(0.D0,0.D0)
      EP(4,3) = DCMPLX(ALP1,0.D0)
      EP(5,3) = DCMPLX(GAM1,0.D0)
      EP(6,3) = DCMPLX(0.D0,0.D0)
C      
      EP(1,4) = DCMPLX(0.D0,0.D0)
      EP(2,4) = DCMPLX(0.D0,BET1)
      EP(3,4) = DCMPLX(0.D0,0.D0)
      EP(4,4) = DCMPLX(0.D0,ALP1)
      EP(5,4) = DCMPLX(0.D0,GAM1)
      EP(6,4) = DCMPLX(0.D0,0.D0)
C
      EP(1,5) = DCMPLX(0.D0,0.D0)
      EP(2,5) = DCMPLX(0.D0,0.D0)
      EP(3,5) = DCMPLX(GAM1,0.D0)
      EP(4,5) = DCMPLX(0.D0,0.D0)
      EP(5,5) = DCMPLX(BET1,0.D0)
      EP(6,5) = DCMPLX(ALP1,0.D0)   
C
      EP(1,6) = DCMPLX(0.D0,0.D0)
      EP(2,6) = DCMPLX(0.D0,0.D0)
      EP(3,6) = DCMPLX(0.D0,GAM1)
      EP(4,6) = DCMPLX(0.D0,0.D0)
      EP(5,6) = DCMPLX(0.D0,BET1)
      EP(6,6)= DCMPLX(0.D0,ALP1)    
C
      EP(1,7) = DCMPLX(ALP2,0.D0) 
      EP(2,7) = DCMPLX(0.D0,0.D0)
      EP(3,7) = DCMPLX(0.D0,0.D0)
      EP(4,7) = DCMPLX(BET2,0.D0)
      EP(5,7) = DCMPLX(0.D0,0.D0)
      EP(6,7) = DCMPLX(GAM2,0.D0)
C 
      EP(1,8) = DCMPLX(0.D0,ALP2) 
      EP(2,8) = DCMPLX(0.D0,0.D0)
      EP(3,8) = DCMPLX(0.D0,0.D0)
      EP(4,8) = DCMPLX(0.D0,BET2)
      EP(5,8) = DCMPLX(0.D0,0.D0)
      EP(6,8) = DCMPLX(0.D0,GAM2) 
C                               
      EP(1,9) = DCMPLX(0.D0,0.D0)
      EP(2,9) = DCMPLX(BET2,0.D0)
      EP(3,9) = DCMPLX(0.D0,0.D0)
      EP(4,9) = DCMPLX(ALP2,0.D0)
      EP(5,9) = DCMPLX(GAM2,0.D0)
      EP(6,9) = DCMPLX(0.D0,0.D0)
C      
      EP(1,10)= DCMPLX(0.D0,0.D0)
      EP(2,10)= DCMPLX(0.D0,BET2)
      EP(3,10)= DCMPLX(0.D0,0.D0)
      EP(4,10)= DCMPLX(0.D0,ALP2)
      EP(5,10)= DCMPLX(0.D0,GAM2)
      EP(6,10)= DCMPLX(0.D0,0.D0)
C
      EP(1,11) = DCMPLX(0.D0,0.D0)
      EP(2,11) = DCMPLX(0.D0,0.D0)
      EP(3,11)= DCMPLX(GAM2,0.D0)
      EP(4,11)= DCMPLX(0.D0,0.D0)
      EP(5,11)= DCMPLX(BET2,0.D0)
      EP(6,11)= DCMPLX(ALP2,0.D0)   
C
      EP(1,12)= DCMPLX(0.D0,0.D0)
      EP(2,12)= DCMPLX(0.D0,0.D0)
      EP(3,12)= DCMPLX(0.D0,GAM2)
      EP(4,12)= DCMPLX(0.D0,0.D0)
      EP(5,12)= DCMPLX(0.D0,BET2)
      EP(6,12)= DCMPLX(0.D0,ALP2)
C
      EP(1,13)= DCMPLX(ALP3,0.D0) 
      EP(2,13)= DCMPLX(0.D0,0.D0)
      EP(3,13)= DCMPLX(0.D0,0.D0)
      EP(4,13)= DCMPLX(BET3,0.D0)
      EP(5,13)= DCMPLX(0.D0,0.D0)
      EP(6,13)= DCMPLX(GAM3,0.D0)
C                                     
      EP(1,14)= DCMPLX(0.D0,ALP3) 
      EP(2,14)= DCMPLX(0.D0,0.D0)
      EP(3,14)= DCMPLX(0.D0,0.D0)
      EP(4,14)= DCMPLX(0.D0,BET3)
      EP(5,14)= DCMPLX(0.D0,0.D0)
      EP(6,14)= DCMPLX(0.D0,GAM3) 
C  
      EP(1,15)= DCMPLX(0.D0,0.D0)
      EP(2,15)= DCMPLX(BET3,0.D0)
      EP(3,15)= DCMPLX(0.D0,0.D0)
      EP(4,15)= DCMPLX(ALP3,0.D0)
      EP(5,15)= DCMPLX(GAM3,0.D0)
      EP(6,15)= DCMPLX(0.D0,0.D0)
C      
      EP(1,16)= DCMPLX(0.D0,0.D0)
      EP(2,16)= DCMPLX(0.D0,BET3)
      EP(3,16)= DCMPLX(0.D0,0.D0)
      EP(4,16)= DCMPLX(0.D0,ALP3)
      EP(5,16)= DCMPLX(0.D0,GAM3)
      EP(6,16)= DCMPLX(0.D0,0.D0)
C 
      EP(1,17) = DCMPLX(0.D0,0.D0)
      EP(2,17) = DCMPLX(0.D0,0.D0)
      EP(3,17)= DCMPLX(GAM3,0.D0)
      EP(4,17)= DCMPLX(0.D0,0.D0)
      EP(5,17)= DCMPLX(BET3,0.D0)
      EP(6,17)= DCMPLX(ALP3,0.D0)   
C
      EP(1,18) = DCMPLX(0.D0,0.D0)
      EP(2,18) = DCMPLX(0.D0,0.D0)
      EP(3,18)= DCMPLX(0.D0,GAM3)
      EP(4,18)= DCMPLX(0.D0,0.D0)
      EP(5,18)= DCMPLX(0.D0,BET3)
      EP(6,18)= DCMPLX(0.D0,ALP3)

C
      EP(1,19)= DCMPLX(ALP4,0.D0) 
      EP(2,19)= DCMPLX(0.D0,0.D0)
      EP(3,19)= DCMPLX(0.D0,0.D0)
      EP(4,19)= DCMPLX(BET4,0.D0)
      EP(5,19)= DCMPLX(0.D0,0.D0)
      EP(6,19)= DCMPLX(GAM4,0.D0)
C                                     
      EP(1,20)= DCMPLX(0.D0,ALP4) 
      EP(2,20)= DCMPLX(0.D0,0.D0)
      EP(3,20)= DCMPLX(0.D0,0.D0)
      EP(4,20)= DCMPLX(0.D0,BET4)
      EP(5,20)= DCMPLX(0.D0,0.D0)
      EP(6,20)= DCMPLX(0.D0,GAM4)
C  
      EP(1,21)= DCMPLX(0.D0,0.D0)
      EP(2,21)= DCMPLX(BET4,0.D0)
      EP(3,21)= DCMPLX(0.D0,0.D0)
      EP(4,21)= DCMPLX(ALP4,0.D0)
      EP(5,21)= DCMPLX(GAM4,0.D0)
      EP(6,21)= DCMPLX(0.D0,0.D0)
C      
      EP(1,22)= DCMPLX(0.D0,0.D0)
      EP(2,22)= DCMPLX(0.D0,BET4)
      EP(3,22)= DCMPLX(0.D0,0.D0)
      EP(4,22)= DCMPLX(0.D0,ALP4)
      EP(5,22)= DCMPLX(0.D0,GAM4)
      EP(6,22)= DCMPLX(0.D0,0.D0)
C
      EP(1,23) = DCMPLX(0.D0,0.D0)
      EP(2,23) = DCMPLX(0.D0,0.D0)
      EP(3,23)= DCMPLX(GAM4,0.D0)
      EP(4,23)= DCMPLX(0.D0,0.D0)
      EP(5,23)= DCMPLX(BET4,0.D0)
      EP(6,23)= DCMPLX(ALP4,0.D0)   
C
      EP(1,24)= DCMPLX(0.D0,0.D0)
      EP(2,24)= DCMPLX(0.D0,0.D0)
      EP(3,24)= DCMPLX(0.D0,GAM4)
      EP(4,24)= DCMPLX(0.D0,0.D0)
      EP(5,24)= DCMPLX(0.D0,BET4)
      EP(6,24)= DCMPLX(0.D0,ALP4)
C
C  EXPRESSION DE EPT: TRANSPOSEE DE EP
C
      DO 105 I=1,6
             DO 106 J=1,24
                    EPT(J,I)=EP(I,J)
106          CONTINUE
105   CONTINUE   
C
C  PRODUIT DE EPT*E
C
      DO 107 I=1,24  
             DO 108 J=1,6
             S=(0.,0.)
                     DO 109 K=1,6
                            S=S+EPT(I,K)*E(K,J)
 109                 CONTINUE
              EPTE(I,J)=S
 108         CONTINUE
107   CONTINUE
C
C  CALCUL DE EPT*E*EP
C
      DO 110 I=1,24
             DO 111 J=1,24  
             S=(0.,0.)
                    DO 112 K=1,6
                           S=S+EPTE(I,K)*EP(K,J)
  112               CONTINUE
             RIG(I,J)=S
 111         CONTINUE  
110   CONTINUE  
C
C EXPRESSION DE LA PARTIE SUPERIEURE DE LA MATRICE DE RIGIDITE
C
      DO 113 J=1,24
             DO 114 I=1,J
                    K=J*(J-1)/2 +I
                    AEC(K)=RIG(I,J)
 114         CONTINUE
113   CONTINUE 
C
C ON NE GARDE QUE LA PARTIE REELLE
C
      DO 115 I=1,300
             AE(I)=DBLE(AEC(I))
 115  CONTINUE
C 
      RETURN
C
      END

