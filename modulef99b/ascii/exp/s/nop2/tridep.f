      SUBROUTINE TRIDEP(COOR,NE,SIMP,VOIS,P,NSDEP,NSFIN,IER,
     +                   TRAITE,BASE,NEMAX,IMPRE)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : RECHERCHE LE TRIANGLE CONTENANT LE POINT P EN PARTANT DE
C   ---   NSDEP, RESULTAT DANS NSFIN  ( NSDEP NE DOIT PAS ETRE BIDON  )
C   OUT :  IER : - 1 : ERREUR
C   ---        :   0 : P DANS NSFIN   
C              : IFACE ( DE 1 A 4 ) : P SUR LA FACE IER DE NSFIN
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL G INRIA  1994 (NOUVELLE VERSION)
C  .................................................................. 
      INTEGER ESSAI,NE,P,NSDEP,IER
      REAL    COOR(2,*)
      INTEGER SIMP(3,*),VOIS(3,*)
      INTEGER TRAITE(NEMAX),BASE
      REAL *8 VOLUME(3),EPS,EPSRA,EPSNU,VOLTOT 
      REAL RATIO
      REAL*8  AB1,AB2,AC1,AC2,AP1,AP2
      REAL*8  XYZABC(3,2),XYZP(2)
      INTEGER I,J,JP,KK,IA,NSFIN
      INTEGER IVNEG,IVNUL,IVPOS,IEL,N1,NBNEG 
C                                             
      NSFIN = NSDEP 
C     ---   LE POINT EST-IL DANS UN ELEMENT NSFIN ? 
      ESSAI  = 0   
      RATIO  = 1.E-06 
      EPSNU  = 1. 
      DO 2 I=1,2 
         XYZP(I) = DBLE(COOR(I,P)) 
    2 CONTINUE 
C   
  100 CONTINUE
      ESSAI = ESSAI + 1
      IF ( ESSAI .GT.  NE ) THEN 
         IER = - 1
         PRINT *,' %% TRIDEP : POUR ',P,' PAS DE DEPART',NE,ESSAI
         RETURN
      END IF 
C
C     ----------------------------------------------------------
C     ------   RECHERCHE PAR RAPPORT A NSFIN             -------
C     ----------------------------------------------------------
      IEL         = NSFIN  
      TRAITE(IEL) = BASE  
C     ---------------------------------------------
C     ------   LES 3 VOLUMES DE TEST         ------ 
C     ---------------------------------------------
C     ------   ELEMENT DE BASE DE LA RECHERCHE   ------ 
C     ------   CHARGEMENT DBLE     ------
      DO 3 J=1,3
         IA = ABS(SIMP(J,IEL)) 
         DO 3 I=1,2
            XYZABC(J,I) = DBLE(COOR(I,IA))
    3 CONTINUE 
C
C     ------   LES 3 VOLUMES DU TEST DE POSITION   ------  
C
      AB1  = XYZABC(2,1) - XYZABC(1,1)
      AC1  = XYZABC(3,1) - XYZABC(1,1)
C
      AB2  = XYZABC(2,2) - XYZABC(1,2)
      AC2  = XYZABC(3,2) - XYZABC(1,2)
C
C     ------   LE VOLUME DE TEST 
C 
      VOLTOT  =  AB1 * AC2  - AB2 * AC1  
      EPS     = RATIO * VOLTOT 
      EPSRA   = - 0.01 * EPS 
C              --------------------------------
C              ------   P EN 2           ------
C              ------   ==> VOLUME(2)    ------
C              --------------------------------
      AP1  = XYZP(1)      - XYZABC(1,1)
C
      AP2  = XYZP(2)      - XYZABC(1,2)
C
      VOLUME(2)  =  AP1 * AC2  - AP2 * AC1 
      IF ( VOLUME(2) .LE.   EPSRA ) THEN  
         IVNEG = 2  
         GO TO 121
      END IF
C
C              --------------------------------
C              ------   P EN 3           ------
C              ------   ==> VOLUME(3)   ------
C              --------------------------------
      VOLUME(3)  =  AB1 * AP2  - AB2 * AP1
      IF ( VOLUME(3) .LE.   EPSRA ) THEN  
         IVNEG = 3  
         GO TO 121
      END IF
C
C              --------------------------------
C              ------   P EN 1           ------
C              ------   ==> VOLUME(1)   ------
C              --------------------------------
      AB1  = XYZABC(2,1) - XYZP(1)
      AC1  = XYZABC(3,1) - XYZP(1)
C
      AB2  = XYZABC(2,2) - XYZP(2)
      AC2  = XYZABC(3,2) - XYZP(2)
C
      VOLUME(1)  =  AB1 * AC2  - AB2 * AC1
      IF ( VOLUME(1) .LE.   EPSRA ) THEN  
         IVNEG = 1  
         GO TO 121
      END IF
C     -------------------------------------------------------
C     ------   FIN DU CALCUL DES (AU PLUS) 3 VOLUMES   ------
C     -------------------------------------------------------
      IVPOS = 0
      IVNUL = 0 
      DO 4 I=1,3
         IF ( VOLUME(I) .GT. EPS ) THEN
            IVPOS = IVPOS + 1
         ELSE 
            IVNUL = IVNUL + 1 
         END IF  
    4 CONTINUE 
C
      IF ( IVNUL .GE. 2 ) THEN 
         RATIO = 0.1 * RATIO 
         IF ( RATIO .GE. 1.E-06 ) THEN
            BASE = BASE + 1
            GO TO 100  
         END IF
      END IF
C
      IF ( IVPOS .EQ. 3 ) THEN 
C        ----   3 POSITIFS : ON A TROUVE ------------------> FIN
         NSFIN = IEL 
         IER = 0 
CC         PRINT *,' TRIDEP REPOND : ',NSFIN,' POUR LE POINT ',P,
CC     &           ' AVEC ',VOLUME,' EN ',ESSAI,' ESSAIS '
CC         PRINT *,' TRIDEP : NUL POS : ',IVNUL,IVPOS,IER 
         RETURN
      ELSE IF ( IVNUL .NE. 0 ) THEN 
C        ----   UN OU PLUSIEURS NULS : ON CONTINUE 
         IF ( IVNUL .EQ. 1 ) THEN
            NSFIN = IEL 
            DO 8 I=1,3 
               IF ( VOLUME(I) .GE.  EPSRA .AND. 
     +              VOLUME(I) .LT.   EPS ) THEN
                   IER = I   

C        ----   1 NUL : ON A TROUVE      ------------------> FIN 
C
                   NVOIS = VOIS(I,IEL) 
                   IWNUL = 1
                   DO 5 J=1,3
                      IA = ABS(SIMP(J,NVOIS))
                      DO 5 II=1,2
                         XYZABC(J,II) = DBLE(COOR(II,IA))
    5              CONTINUE 
                   AP1  = XYZP(1)      - XYZABC(1,1)
C                
                   AP2  = XYZP(2)      - XYZABC(1,2)
C
                   VOLUME(2)  =  AP1 * AC2  - AP2 * AC1  
                   IF ( VOLUME(2) .LE. EPSNU ) THEN 
                      IER = 0
CC         PRINT *,' TRIDEP REPOND : ',NSFIN,' POUR LE POINT ',P,
CC     &           ' AVEC ',VOLUME,' EN ',ESSAI,' ESSAIS '
CC         PRINT *,' TRIDEP : NUL POS : ',IVNUL,IVPOS,IER 
                      RETURN
                   END IF
                   VOLUME(3)  =  AB1 * AP2  - AB2 * AP1
                   IF ( VOLUME(3) .LE. EPSNU ) THEN 
                      IER = 0
CC         PRINT *,' TRIDEP REPOND : ',NSFIN,' POUR LE POINT ',P,
CC     &           ' AVEC ',VOLUME,' EN ',ESSAI,' ESSAIS '
CC         PRINT *,' TRIDEP : NUL POS : ',IVNUL,IVPOS,IER 
                      RETURN
                   END IF
                   AB1  = XYZABC(2,1) - XYZP(1)
                   AC1  = XYZABC(3,1) - XYZP(1)
C
                   AB2  = XYZABC(2,2) - XYZP(2)
                   AC2  = XYZABC(3,2) - XYZP(2)
C
                   VOLUME(1)  =  AB1 * AC2  - AB2 * AC1
                   IF ( VOLUME(1) .LE. EPSNU ) THEN 
                      IER = 0
CC         PRINT *,' TRIDEP REPOND : ',NSFIN,' POUR LE POINT ',P,
CC     &           ' AVEC ',VOLUME,' EN ',ESSAI,' ESSAIS '
CC         PRINT *,' TRIDEP : NUL POS : ',IVNUL,IVPOS,IER 
                      RETURN
                   END IF
CC         PRINT *,' TRIDEP REPOND POUR ',P,NSFIN,I,
CC     &           ' AVEC ',VOLUME,' EN ',ESSAI,' ESSAIS '
CC         PRINT *,' TRIDEP : NUL POS : ',IVNUL,IVPOS,IER 
                   RETURN  
               END IF
    8      CONTINUE
           PRINT *,' TRIDEP : BIZZARE (31) ',P,NBNEG,IVNUL,VOLUME,EPS
           IER = -1
           CALL TILT
         ELSE
C        ---   PLUS DE 1 NUL : POINTS CONFONDUS   ----------> FIN
           IER = - NSFIN
           IF ( IMPRE .NE. -20 ) THEN
           PRINT *,' TRIDEP : NEG NUL POS : ',NBNEG,IVNEG,
     +                                      IVNUL,IVPOS,IER 
           PRINT *,' %% TRIDEP : POINTS CONFONDUS ENTRE ',P,
     &           ' ET ',(SIMP(KK,NSFIN),KK=1,3),NSFIN
           PRINT *,' %% TRIDEP : A CAUSE DES VOLUMES ',VOLUME,
     &           ' POUR EPS ',EPS,' ET VOLTOT ',VOLTOT
           PRINT *,' POINT ',P,' : ',COOR(1,P),COOR(2,P)
           DO 9 I=1,3
             JP = ABS(SIMP(I,NSFIN))
             PRINT *,' POINT ',JP,' : ',COOR(1,JP),COOR(2,JP)
    9      CONTINUE 
           END IF 
           RETURN
         END IF 
      END IF
C
  121 CONTINUE
C     ----  AU MOINS UN NEGATIF :
      NSFIN = VOIS(IVNEG,IEL) 
      IF ( NSFIN .NE. 0 ) THEN  
         IF ( TRAITE(NSFIN) .NE. BASE ) THEN
            GO TO 100 
         END IF
      ELSE
         DO 10 J=1,3 
            NSFIN = VOIS(J,IEL)
            IF ( NSFIN .NE. 0 ) THEN  
               IF ( TRAITE(NSFIN) .NE. BASE ) THEN
                  GO TO 100  
               END IF
            END IF
   10    CONTINUE 
      END IF 
C
      DO 11 I=NE,1,-1 
         IF ( TRAITE(I) .NE. BASE .AND. SIMP(1,I) .NE. 0 ) THEN  
             NSFIN = I
             GO TO 100 
         END IF
   11 CONTINUE
      PRINT *,' TRIDEP : BIZZARE (2) POUR LE POINT ',P
      IER = -1
      CALL TILT
      END
