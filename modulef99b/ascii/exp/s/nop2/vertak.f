      SUBROUTINE VERTAK(NE,IPIN,NBTET,NDET,COOR,
     +                  SIMP,VOIS,CENTRE,RAYON,PHASE,NBFAC,FACOUT,
     +                  IFAC,NEMAX,NPMAX)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : 
C     ---    VERIFIER L'ETOILEMENT
C            SI TOUT OK : REMPLIR FACOUT
C              FACOUT(1:4,I) : LES 2 EXTREMITES DE L'ARETE EXTERNE
C                              LE VOISIN EXTERNE, SON VOYEUR DU DETRUIT
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL G INRIA 1989    (NOUVELLE VERSION 1994)
C     .................................................................
      PARAMETER ( LMOT = 1024 , LMOT3 = 3 * LMOT )
      INTEGER SIMP(3,NEMAX),VOIS(3,NEMAX)
      REAL    COOR(2,NPMAX),CENTRE(2,NEMAX),RAYON(NEMAX) 
      REAL*8  COIPIN(2),COORB(2),COORC(2),VOLUME,DIST
      REAL*8  ARETE(3),PERI,MAXARE,QUAL,EPSQ
      REAL    GAMMA 
      INTEGER RANG,PHASE,NDET(NBTET),POIN(LMOT),POIF(LMOT),
     +        FACOUT(4,LMOT),LISTE(LMOT)
      REAL SURFAC(LMOT)
      INTEGER NFACE(2,3)
      INTEGER BAS,HAUT,MILIEU
      COMMON /V2DINI/IELDEP,GAMMA
      DATA NFACE /3,2, 1,3, 2,1/
  200 FORMAT(' %% VERTAK : ERREUR CHAINAGE 1 ' )                        #F
C 200 FORMAT(' %% VERTAK : ERROR WHEN CHAINING CASE 1 ' )               #GB
C
      IMPRIM = IINFO('IMPRIMANTE') 
C 
      COIPIN(1) = DBLE(COOR(1,IPIN))       
      COIPIN(2) = DBLE(COOR(2,IPIN))       
C     
CC      EPSQ  = 1. + 1.D-05 
      EPSQ  = 1. + 512. * 1.D-05 *  GAMMA
  100 CONTINUE
C     
      DO 1 RANG=1,NBFAC
         IB    = FACOUT(1,RANG)
         IC    = FACOUT(2,RANG)
         COORB(1) = DBLE(COOR(1,IB))
         COORB(2) = DBLE(COOR(2,IB))
         COORC(1) = DBLE(COOR(1,IC))
         COORC(2) = DBLE(COOR(2,IC)) 
         DIST = (COORB(1) - COORC(1))**2 + (COORB(2)-COORC(2))**2
         ARETE(1) = DIST
         DIST = GAMMA * DIST  
         VOLUME = - ( COORB(1) - COIPIN(1) ) * ( COORC(2) - COIPIN(2) )
     +            + ( COORB(2) - COIPIN(2) ) * ( COORC(1) - COIPIN(1) )
         IF ( VOLUME .LT.  DIST ) THEN 
C           ------   REJET :
            IF ( VOLUME .LE. - DIST ) THEN
               IFAC =   RANG
            ELSE
               IFAC = - RANG
            END IF 
            RETURN 
         ELSE 
C           ------   ACCEPTATION : VERIFICATION 
            ARETE(2) = 
     +         (COORB(1) - COIPIN(1))**2 + (COORB(2)-COIPIN(2))**2
            ARETE(3) = 
     +         (COORC(1) - COIPIN(1))**2 + (COORC(2)-COIPIN(2))**2 
            ARETE(1) = SQRT(ARETE(1))
            ARETE(2) = SQRT(ARETE(2))
            ARETE(3) = SQRT(ARETE(3))
            PERI = ARETE(1) + ARETE(2) + ARETE(3)
            MAXARE = MAX(ARETE(1),ARETE(2),ARETE(3))
            QUAL = ( PERI - MAXARE ) / MAXARE
            IF ( QUAL .LE.  EPSQ ) THEN 
C              ---  AJOUTER LE VOISIN 
               IFAC = - RANG
               RETURN
            END IF
         END IF  
         SURFAC(RANG) = VOLUME
         IEL1 = FACOUT(4,RANG)
         IFA  = FACOUT(3,RANG)
         IELV = VOIS(IFA,IEL1)
         FACOUT(4,RANG) = IELV
         IF ( IELV .NE. 0 ) THEN
            IND = 0
            DO 6 K=1,3
               IF ( ABS(VOIS(K,IELV)) .EQ. IEL1 ) THEN
                  IND = K
                  GO TO 7
               END IF
    6       CONTINUE
    7       CONTINUE
            FACOUT(3,RANG) = IND
         END IF 
    1 CONTINUE 
      IFAC = 0
C     
      DO 19 I=1,NBTET
C        ---   ANCIEN NUMERO :  REMPLACEMENT :
         LISTE(I) = NDET(I)
   19 CONTINUE
      DO 20 I=NBTET+1,NBFAC
C        ---   NOUVEAU NUMERO :  CREATION :
         NE       = NE + 1
         LISTE(I) = NE
   20 CONTINUE
      DO 30 RANG=1,NBFAC
         IEL = LISTE(RANG)
         IC  = FACOUT(1,RANG)
         IB  = FACOUT(2,RANG)
         POIF(RANG)   = RANG
         POIN(RANG)   = IB
C        ---   VOISIN DE LA FACE EXTERNE ( CF LISTAC ) :
         IELV = FACOUT(4,RANG)
         VOIS(1,IEL) = IELV
         IF ( IELV .NE. 0 ) THEN
            IVOY = FACOUT(3,RANG)
            VOIS(IVOY,IELV) = IEL
         END IF
C        ---   ENUMERATION DES SOMMETS DU TRIANGLE :
         SIMP(1,IEL) = IPIN
         SIMP(2,IEL) = IB
         SIMP(3,IEL) = IC 
C        ---   MISE A JOUR ET RAYON ET CENTRE : 
         CALL CALRCE(COOR,SIMP(1,IEL),SURFAC(RANG),CENTRE(1,IEL),
     +              RAYON(IEL)) 
   30 CONTINUE 
C     ---  INIT DE LA RECHERCHE  POUR LE POINT SUIVANT :
      IELDEP = LISTE(NBFAC)
C     ---   VOISINAGE INTERNE A LA TACHE :
      CALL TRIEN2(POIN,POIF,NBFAC)
C     ---   A ) CHAINAGE DES FACES EXTERNES :
      I       = 1
      IDEB    = FACOUT(2,POIF(I))
      POIN(1) = I
      IFIN    = 0
   40 CONTINUE
      BAS     = 1
      HAUT    = NBFAC
      IF ( IFIN .NE. IDEB ) THEN
         IFIN = FACOUT(1,POIF(POIN(I)))
C        --  CHERCHER IFIN DANS CRITER :
   50    CONTINUE
         IF ( BAS .LT. HAUT ) THEN
            MILIEU = ( BAS + HAUT ) / 2
            ITEST = FACOUT(2,POIF(MILIEU))
            IF (  IFIN .LT. ITEST ) THEN
               HAUT = MILIEU - 1
               GO TO 50
            ELSE IF ( IFIN .GT. ITEST) THEN
               BAS  = MILIEU + 1
               GO TO 50
            ELSE
               I = I + 1
               POIN(I) = MILIEU
               GO TO 40
            END IF
        ELSE
            ITEST = FACOUT(2,POIF(BAS))
            IF ( ITEST .NE. IFIN ) THEN
               WRITE (IMPRIM,200)  
               CALL TILT
            ELSE
               I = I + 1
               POIN(I) = BAS
               GO TO 40
            END IF
        END IF
      END IF
C     ---   MISE A JOUR DES VOISINS INTERNES A LA TACHE :
      DO 60 I=1,NBFAC
         J = POIN(I)
         IP1 = POIN( I + 1 )
         IF ( I .GT. 1 ) THEN
            IM1 = POIN( I - 1 )
         ELSE
            IM1 = POIN(NBFAC)
         END IF
         IELP1 = LISTE(POIF(IP1))
         IELM1 = LISTE(POIF(IM1))
         IEL   = LISTE(POIF(J))
         VOIS(2,IEL) = IELP1
         VOIS(3,IEL) = IELM1
   60 CONTINUE
C        ---   SUPPRESSION D'ANCIENS :
      IF ( NBFAC .LT. NBTET ) THEN
         DO 70 I=NBFAC+1,NBTET
            IEL = NDET(I)
            SIMP(1,IEL) = 0
   70    CONTINUE
      END IF 
      END
