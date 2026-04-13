      SUBROUTINE EC3P1V(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  VOL,LVOL,ICNTR1,CNTR2,CNTR3)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTES
C          AU BARYCENTRE DE L ELEMENT
C  ---     TETRAEDRE P1 DROIT COMPLEXE
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE , INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL   : CODE D ISOTROPIE: -2 (ANI*) -1 (ORTHO*) 1(ISO*)
C   NMMAST  : NOMBRE DE MOTS DE LA MATRICE
C   NTYTA   : SON TYPE
C   NINDI   : NOMBRE DE SES INDICES
C   NSTOC   : SON MODE DE STOCKAGE . ( -1 NON SYMETRIQUE   )
C   X,Y,Z   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   VOL     : TABLEAU DES DONNEES PHYSIQUES VOLUMIQUES
C   LVOL    : SA LONGUEUR
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C  ICNTR1  : TABLEAU DESCRIPTIF DES TABLEAUX CNTR2 ET CNTR3
C  CNTR2   : LES COORDONNEES DU BARYCENTRE
C  CNTR3   : MATRICE ELEMENTAIRE DES CONTRAINTES
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : NADIA LABED PARIS 6 1992
C ...................................................................
C
      DOUBLE PRECISION CNTR3,VOL,DELTA,DRSIG,DELT,
     +                 ELASR,ELASI,VOLR,VOLI,
     +                 X21,X31,X41,Y21,Y31,Y41,Z21,Z31,Z41,
     +                 X32,X42,Y32,Y42,Z32,Z42 
C
      DOUBLE COMPLEX   EP,E,S,SIG
      DOUBLE PRECISION ALP1,ALP2,ALP3,ALP4,BET1,BET2,BET3,BET4,
     +                 GAM1,GAM2,GAM3,GAM4
C
      DIMENSION CNTR3(*),X(*),Y(*),Z(*),VOL(*),NOTEL(*),
     +          ICNTR1(*),CNTR2(*),E(6,6),SIG(6,24),DRSIG(6,24),
     +          ELASR(6,6),ELASI(6,6),EP(6,24),VOLR(21),VOLI(21) 
C
      COMMON/THELA0/INDICV,IN2,IN3,INDICP,DELTA,NXZ(1018)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST  =14 +(24*6)*NBREMO  
C
C      NMMAST = 302
      NSTOC   = -1
      IF (NOCAL-1) 1,1,2
    1 CONTINUE
C
C  INITIALISATIONS
C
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
      IF (INDICP) 5,5,8
5     CONTINUE
      INDICP = 1 
8     CONTINUE
C
C  DEFINITION DES TABLEAUX 2 ET 3
C
      ICNTR1( 1) = 1
      ICNTR1( 2) = 10
      ICNTR1( 3) = 14
      ICNTR1( 4) = 2
      ICNTR1( 5) = 3
      ICNTR1( 6) = 1
      ICNTR1( 7) = NTYTA
      ICNTR1( 8) = 6
      ICNTR1( 9) = 24
      ICNTR1(10) = 0
C
      CNTR2(1) = ( X(1)+X(2)+X(3)+X(4))/4.
      CNTR2(2) = ( Y(1)+Y(2)+Y(3)+Y(4))/4.
      CNTR2(3) = ( Z(1)+Z(2)+Z(3)+Z(4))/4.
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
      DO 101 I=1,21
           VOLR(I)=0.
           VOLI(I)=0.
101   CONTINUE
      DO 102 I=1,6
           VOLR(I)=VOL(2*I-1)
           VOLI(I)=VOL(2*I)
102   CONTINUE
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
      DO 104 I=1,21
           VOLR(I)=0.
           VOLI(I)=0.
104   CONTINUE
      VOLR(1)=VOL(1)
      VOLI(1)=VOL(2)
      VOLR(2)=VOL(3)
      VOLI(2)=VOL(4)   
C  
500   CONTINUE
      CALL V73ELA(VOLR,NOTEL,ELASR)  
      CALL V73ELA(VOLI,NOTEL,ELASI)   
C                                   
      DELT=ABS(DELTA)
C
      DO 110 J=1,6
             DO 111 I=1,6 
                 E(I,J)=DCMPLX(ELASR(I,J),ELASI(I,J))/DELT
111          CONTINUE 
110   CONTINUE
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
      BET2=-( X31*Z41-X41*Z31)
      GAM2=+(X31*Y41-X41*Y31)
C 
      ALP3= -( Y21*Z41-Y41*Z21)
      BET3=+(X21*Z41-X41*Z21)
      GAM3= -( X21*Y41-X41*Y21)
C
      ALP4=+(Y21*Z31-Y31*Z21)
      BET4= -( X21*Z31-X31*Z21)
      GAM4=+(X21*Y31-X31*Y21)
C
C EXPRESSION DE LA MATRICE EP: DERIVEE DES POLY. DE BASE
C 
C
C  INITIALISATION
C
      DO 73 I=1,6
             DO 74 J=1,24
                    EP(I,J)=(0.,0.)   
74    CONTINUE
73    CONTINUE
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
      DO 300 I=1,6 
             DO 301 J=1,24 
                S=(0.,0.)
                     DO 302 K=1,6
                            S=S+E(I,K)*EP(K,J)
  302                CONTINUE
             SIG(I,J)=S
 301        CONTINUE
300   CONTINUE 
C
      DO 660 I=1,6
           DO 661 J=1,24 
                     DRSIG(I,J)=DBLE(SIG(I,J))
661        CONTINUE                     
660   CONTINUE
C  
C    SIGMA11; ON NE GARDE QUE LA PARTIE REELLE
C 
      K=1
      DO 303 I=1,24
             CNTR3(K)=DRSIG(1,I)
             K=K+6
 303  CONTINUE
C
C    SIGMA22 ; ON NE GARDE QUE LA PARTIE REELLE 
C
      K=2
      DO 304 I=1,24
             CNTR3(K)=DRSIG(2,I)
             K=K+6
 304  CONTINUE
C
C    SIGMA33; ON NE GARDE QUE LA PARTIE REELLE
C
      K=3
      DO 305 I=1,24
             CNTR3(K)=DRSIG(3,I)
             K=K+6
 305  CONTINUE
C
C   SIGMA12 ; ON NE GARDE QUE LA PARTIE REELLE
C
      K=4
      DO 306 I=1,24
             CNTR3(K)=DRSIG(4,I)
             K=K+6
 306  CONTINUE
C
C   SIGMA23; ON NE GARDE QUE LA PARTIE REELLE
C
      K=5
      DO 307 I=1,24
             CNTR3(K)=DRSIG(5,I)
             K=K+6
 307  CONTINUE
C
C   SIGMA31 ; ON NE GARDE QUE LA PARTIE REELLE
C
      K=6
      DO 308 I=1,24
             CNTR3(K)=DRSIG(6,I)
             K=K+6
 308  CONTINUE 
C
      RETURN
C
      END

