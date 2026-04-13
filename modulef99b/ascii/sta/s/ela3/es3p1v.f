      SUBROUTINE ES3P1V(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,
     +                  VOL,LVOL,SUR,LSUR,NOREF,NDSM,BE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. ES3P1V
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DU SECOND MEMBRE ELEMENTAIRE VISCOELASTIQUE
C  ---      TETR3P1V (TETRAEDRE P1 DROIT COMPLEXE)
C          CAS COMPLEXE: ON DOUBLE LA TAILLE DE BE  
C          ------------
C
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOCAL   : 1 AU PREMIER PASSAGE INITIALISATIONS A FAIRE. 2 SINON
C   NOTEL   :  ( SANS EFFET ICI)
C   NMMAST  : NOMBRE DE MOTS DU TABLEAU RESULTAT
C   NTYTA   : SON TYPE
C   NINDI   : LE NOMBRE DE SES INDICES ( 2 ICI)
C   NSTOC   : SON MODE DE STOCKAGE ( -1 NON SYMETRIQUE)
C   X,Y,Z   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C   VOL     : TABLEAU DES DONNEES PHYSIQUES VOLUMIQUES
C   LVOL    : SA LONGUEUR
C   SUR     : TABLEAU DES DONNEES PHYSIQUES SURFACIQUES
C   LSUR    : SA LONGUEUR
C   NOREF   : TABLEAU DES NUMEROS DES FRONTIERES
C   NDSM    : NOMBRE DE CAS DE CHARGE
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   BE      : TABLEAU DES SECONDS MEMBRES
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : NADIA LABED PARIS 6 1992
C ...................................................................
      DOUBLE PRECISION BE,VOL,SUR,DESUR,DELTA,V
      DIMENSION BE(NDSM,*),X(*),Y(*),Z(*),NOREF(*)
      DIMENSION SUR(NDSM,6,*),VOL(NDSM,6,*)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,DELTA,DESUR(12),NXZ(994)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST  =24*NDSM*NBREMO
      NSTOC   =-1
      IF (NOCAL-1) 1,1,2
    1 CONTINUE
C
C  INITIALISATIONS
C
      NTYTA   = 5
      NINDI   = 2
      LVOL    = 24*NDSM*NBREMO
      LSUR    = 18*NDSM*NBREMO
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
C  CONTRIBUTION VOLUMIQUE
C 
      V  = DELTA / .24D+02
      DO 5 N=1,NDSM
         DO 5 J=1,4
            DO 5 I=1,6
               IJ = 6*(J-1) + I
               BE(N,IJ) = ((-1.D+00)**(I+1))*VOL(N,I,J) * V 
    5 CONTINUE                      
C
C  CONTRIBUTION DES FACES
C
      NFACE = 3
      IF (NOREF(1)) 8,8,6
    6 CONTINUE 
      IND1 =1
      IND2 =3
      IND3 =2
      CALL E13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(1))
      DO 7 N=1,NDSM
         DO 7 I=1,6
            BE(N,   I) = BE(N,   I)+
     +                   ((-1.D+00)**(I+1))*DESUR(1)*SUR(N,I,1)/.6D+01
            BE(N,12+I) = BE(N,12+I)+
     +                   ((-1.D+00)**(I+1))*DESUR(2)*SUR(N,I,2)/.6D+01
            BE(N, 6+I) = BE(N, 6+I)+
     +                   ((-1.D+00)**(I+1))*DESUR(3)*SUR(N,I,3)/.6D+01
    7 CONTINUE
C
    8 IF (NOREF(2)) 11,11,9
    9 CONTINUE  
      IND1 =1
      IND2 =4
      IND3 =3
      CALL E13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(4))
      DO 10 N=1,NDSM
         DO 10 I=1,6
            BE(N,   I) = BE(N,   I)+
     +                   ((-1.D+00)**(I+1))*DESUR(4)*SUR(N,I,4)/.6D+01
            BE(N,18+I) = BE(N,18+I)+
     +                   ((-1.D+00)**(I+1))*DESUR(5)*SUR(N,I,5)/.6D+01
            BE(N,12+I) = BE(N,12+I)+
     +                   ((-1.D+00)**(I+1))*DESUR(6)*SUR(N,I,6)/.6D+01 
C
   10 CONTINUE 
C
   11 IF (NOREF(3)) 14,14,12
   12 CONTINUE  
      IND1 =1
      IND2 =2
      IND3 =4
      CALL E13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(7))
      DO 13 N=1,NDSM
         DO 13 I=1,6
            BE(N,   I) = BE(N,   I)+
     +                   ((-1.D+00)**(I+1))*DESUR(7)*SUR(N,I,7)/.6D+01
            BE(N, 6+I) = BE(N, 6+I)+
     +                   ((-1.D+00)**(I+1))*DESUR(8)*SUR(N,I,8)/.6D+01
            BE(N,18+I) = BE(N,18+I)+
     +                   ((-1.D+00)**(I+1))*DESUR(9)*SUR(N,I,9)/.6D+01
   13 CONTINUE
C
   14 IF (NOREF(4)) 17,17,15
   15 CONTINUE  
      IND1 =2
      IND2 =3
      IND3 =4
      CALL E13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DESUR(10))  
      DO 16 N=1,NDSM
         DO 16 I=1,6   
            BE(N, 6+I) = BE(N, 6+I)+
     +                 ((-1.D+00)**(I+1))*DESUR(10)*SUR(N,I,10)/.6D+01
            BE(N,12+I) = BE(N,12+I)+
     +                 ((-1.D+00)**(I+1))*DESUR(11)*SUR(N,I,11)/.6D+01
            BE(N,18+I) = BE(N,18+I)+
     +                 ((-1.D+00)**(I+1))*DESUR(12)*SUR(N,I,12)/.6D+01
   16 CONTINUE
C
   17 CONTINUE
C  
      END
