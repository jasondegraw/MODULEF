      SUBROUTINE VERTAC(NE,DELETE,IPIN,NBDEP,NEDEPA,NBTET,NDET,POINT,
     +                  NSIMP,NVOIS,CENTRE,RAYON,PHASE,NBFAC,FACOUT,
     +                  IFAC,NEMAX,NPMAX)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : A) DRESSER LA LISTE DES POINTS DES ELEMENTS NSIMP
C     ---   B) DRESSER LA LISTE DES FACES EXTERNES
C           C) DRESSER LA LISTE DES POINTS DES FACES
C           D) VERIFIER L'ETOILEMENT
C           E) SI TOUT OK : REMPLIR FACOUT
C              FACOUT(1:4,I) : LES 2 EXTREMITES DE L'ARETE EXTERNE
C                              LE VOISIN EXTERNE, SON VOYEUR DU DETRUIT
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL G INRIA 1989
C     .................................................................
      COMMON /CRIINI/CRITER,NPINIT,L1,L2
      PARAMETER ( LMOT = 1024 , LMOT3 = 3 * LMOT )
      INTEGER NSIMP(3,NEMAX),NVOIS(3,NEMAX)
      REAL    POINT(2,NPMAX),CENTRE(2,NEMAX),RAYON(NEMAX)
      INTEGER RANG,PHASE,NDET(NBTET),POIN(LMOT),POIF(LMOT),
     +        FACOUT(4,1024),LISTE(LMOT)
      INTEGER SIMP(3),NEDEPA(2),ORDRE(LMOT3),CODE(2,LMOT3)
      REAL SURFAC(LMOT)
      INTEGER NFACE(2,3)
      INTEGER BAS,HAUT,MILIEU,DELETE
      COMMON /V2DINI/IELDEP
      DATA NFACE /3,2, 1,3, 2,1/
  200 FORMAT(' %% VERTAC : ERREUR CHAINAGE 1 ' )                        #F
C 200 FORMAT(' %% VERTAC : ERROR WHEN CHAINING CASE 1 ' )               #GB
C
      IMPRIM = IINFO('IMPRIMANTE') 
C
  100 CONTINUE
C
      NBPOIN = 0
C      NBPOIF = 0
      NBFAC  = 0
      ICOD   = 0
      IFAC   = 0  
C     -------------------------------------
C     ---  POUR DRESSER LES LISTES        :
C     -------------------------------------
      DO 3 I=1,NBTET
         IEL = NDET(I)
         LISTE(I) = IEL
         NBINIT   = NBPOIN
         DO 1 J=1,3
            NBPOIN = NBPOIN + 1
            POIN(NBPOIN) = NSIMP(J,IEL)
    1    CONTINUE
         DO 2 J=1,3
            NUM1 = POIN(NBINIT+NFACE(1,J))
            NUM2 = POIN(NBINIT+NFACE(2,J))
            ICOD = ICOD + 1
            FACOUT(1,ICOD) = NUM1
            FACOUT(2,ICOD) = NUM2
            FACOUT(3,ICOD) = IEL
            FACOUT(4,ICOD) = J
            IF ( NUM1 .LT. NUM2 ) THEN
               CODE(1,ICOD) = NUM1
               CODE(2,ICOD) = NUM2
            ELSE
               CODE(1,ICOD) = NUM2
               CODE(2,ICOD) = NUM1
            END IF
            ORDRE(ICOD) = ICOD
    2    CONTINUE
    3 CONTINUE
C     --------------------------------------------------
C     ---   LISTE DES FACES EXTERNES  ET ETOILEMENT    :
C     --------------------------------------------------
      CALL TRILEX(CODE,ORDRE,ICOD)
      CODE(1, ICOD + 1 ) = 0
      NBRE   = ICOD + 1
      IP     = 1
    4 CONTINUE
      IF ( IP .LT. NBRE ) THEN
        IP1 = IP + 1
        IF(    CODE(1,IP) .NE. CODE(1,IP1)
     +    .OR. CODE(2,IP) .NE. CODE(2,IP1)) THEN
           NBFAC = NBFAC + 1
           ORDRE(NBFAC) = ORDRE(IP)
           RANG  = ORDRE(NBFAC)
           IB    = FACOUT(1,RANG)
           IC    = FACOUT(2,RANG)
           VOLUME = ( POINT(1,IB) - POINT(1,IPIN) )
     +            * ( POINT(2,IC) - POINT(2,IPIN) )
     +            - ( POINT(2,IB) - POINT(2,IPIN) )
     +            * ( POINT(1,IC) - POINT(1,IPIN) )
           IF ( VOLUME .GE. -.001 ) THEN
              IF ( VOLUME .GT. .1 ) THEN
                 IFAC =  RANG
              END IF
              IF ( ABS( VOLUME ) .LE. .1 D00 ) THEN
                 IFAC = - RANG
              END IF
           END IF
           SURFAC(NBFAC) = - VOLUME
           IEL1 = FACOUT(3,RANG)
           IFA  = FACOUT(4,RANG)
           IELV = NVOIS(IFA,IEL1)
           FACOUT(3,RANG) = IELV
           IF ( IELV .NE. 0 ) THEN
              IND = 0
              DO 6 K=1,3
                 IF ( ABS(NVOIS(K,IELV)) .EQ. IEL1 ) THEN
                    IND = K
                    GO TO 7
                 END IF
    6         CONTINUE
    7         CONTINUE
              FACOUT(4,RANG) = IND
           END IF
           IF ( IFAC .NE. 0 ) THEN  
              IF ( DELETE .EQ. 0 ) THEN
                 RETURN 
              ELSE 
                 IFAC =  ABS (IFAC) 
                 RETURN
              END IF
           END IF
           IP = IP + 1
        ELSE
           IP = IP + 2
        END IF
        GO TO 4
      END IF
C     ----------------------------------------
C     ------   LISTE DES POINTS DES ELEMENTS :
C     ----------------------------------------
      POIN(NBPOIN + 1 ) = 0
      CALL TRIEN1(POIN,NBPOIN)
      NBRE   = NBPOIN + 1
      NBPOIN = 0
      IP     = 1
    9 CONTINUE
      IF ( IP .LT. NBRE ) THEN
         IP1 = IP + 1
         IF ( POIN(IP) .NE. POIN(IP1) ) THEN
           NBPOIN = NBPOIN + 1
           POIN(NBPOIN) = POIN(IP)
         END IF
         IP = IP + 1
         GO TO 9
      END IF
C     -------------
C     ---   BILAN :
C     -------------
      NBPOIF = NBFAC
      IF ( NBPOIN .NE. NBPOIF ) THEN 
C        -------------------------------------
C        ---   TRI DES POINTS DES FACES    :
C        -------------------------------------
         DO 10 I=1,NBFAC
            POIF(I) = MIN( FACOUT(1,I),FACOUT(2,I) )
   10    CONTINUE
         POIF(NBPOIF + 1 ) = 0
         CALL TRIEN1(POIF,NBPOIF)
C        ---   UN POINT EST EN TROP , LE POINT IPPLUS :
         IF ( PHASE .EQ . 1 ) THEN
            IPPLUS = 0
            IP    = 1
            IP1   = IP 
   11       CONTINUE
            IF ( IP .LE. NBPOIN ) THEN
               IF ( POIN(IP) .NE. POIF(IP1) ) THEN
                  IPPLUS = POIN(IP) 
               ELSE
                  IP  = IP + 1
                  IP1 = IP1 + 1 
                  GO TO 11
               END IF 
            END IF
         END IF
C     ---   TROUVER UN ELEMENT DE NDET CONTENANT IPPLUS 
C           N'AYANT PAS TROIS FACES INTERNES A LA TACHE 
C           ET PAS DE DEPART
         DO 18 I=1,NBTET 
               PRINT *,' ELEMENT ', I
               III = NDET(I)
               PRINT *,NSIMP(1,III),NSIMP(2,III),NSIMP(3,III)
            DO 170 J=1,NBDEP 
               PRINT *,'    DEPART ', NEDEPA(J)
               III = NEDEPA(J)
               PRINT *,'   ',NSIMP(1,III),NSIMP(2,III),NSIMP(3,III)
               IF ( NDET(I) .EQ. NEDEPA(J) ) THEN 
                  GO TO 18
               END IF
  170       CONTINUE
            DO 17 J=1,3
               IF ( IPPLUS .EQ. NSIMP(J,NDET(I)) ) THEN
                  IELP = NDET(I) 
                  ITAC = 0
                  DO 171 K=1,3  
                     IELV = NVOIS(K,IELP) 
                     IF ( IELV .NE. 0 ) THEN 
                        DO 172 KK=1,NBTET 
                           IF ( NDET(KK) .EQ. IELV ) THEN 
                              ITAC = ITAC + 1 
                           END IF
  172                   CONTINUE
                     END IF
  171             CONTINUE 
                  IF ( ITAC .EQ. 3 ) THEN  
                     GO TO 18
                  END IF
C                 ---   VIRER IELP DE NDET   ---  
                 DELETE = 1 
                 IDET = 0
                 DO 19 K=1,NBTET
                    IF ( K .NE. I ) THEN
                       IDET = IDET + 1
                       NDET(IDET) = NDET(K)
                    END IF
   19            CONTINUE
                 NBTET = NBTET - 1
C           ----------------------------------------------------------
CCC         PRINT *,' ** VERTAC : ON ENLEVE ',IELP,' DANS LA LISTE'
C           ----------------------------------------------------------
                 GO TO 100
               END IF
   17       CONTINUE
   18    CONTINUE 
         PRINT *,NBTET,NBDEP,ITAC,IPPLUS,I
         CALL TILT
      END IF
C
      DO 20 I=NBTET+1,NBFAC
C        ---   NOUVEAU NUMERO :  CREATION :
         NE       = NE + 1
         LISTE(I) = NE
   20 CONTINUE
      DO 30 I=1,NBFAC
         IEL = LISTE(I)
         RANG = ORDRE(I)
         IC  = FACOUT(1,RANG)
         IB  = FACOUT(2,RANG)
         POIF(I)   = I
         POIN(I)   = IB
C        ---   VOISIN DE LA FACE EXTERNE ( CF LISTAC ) :
         IELV = FACOUT(3,RANG)
         NVOIS(1,IEL) = IELV
         IF ( IELV .NE. 0 ) THEN
            IVOY = FACOUT(4,RANG)
            NVOIS(IVOY,IELV) = IEL
         END IF
C        ---   ENUMERATION DES SOMMETS DU TRIANGLE :
         NSIMP(1,IEL) = IPIN
         NSIMP(2,IEL) = IB
         NSIMP(3,IEL) = IC
C        ---   MISE A JOUR ET RAYON ET CENTRE :
         CALL CALRCE(POINT,NSIMP(1,IEL),SURFAC(I),CENTRE(1,IEL),
     +              RAYON(IEL))
   30 CONTINUE
C     ---  INIT DE LA RECHERCHE  POUR LE POINT SUIVANT :
      IELDEP = LISTE(NBFAC)
C     ---   VOISINAGE INTERNE A LA TACHE :
      CALL TRIEN2(POIN,POIF,NBFAC)
C     ---   A ) CHAINAGE DES FACES EXTERNES :
      I       = 1
      IDEB    = FACOUT(2,ORDRE(POIF(I)))
      POIN(1) = I
      IFIN    = 0
   40 CONTINUE
      BAS     = 1
      HAUT    = NBFAC
      IF ( IFIN .NE. IDEB ) THEN
         IFIN = FACOUT(1,ORDRE(POIF(POIN(I))))
C        --  CHERCHER IFIN DANS CRITER :
   50    CONTINUE
         IF ( BAS .LT. HAUT ) THEN
            MILIEU = ( BAS + HAUT ) / 2
            ITEST = FACOUT(2,ORDRE(POIF(MILIEU)))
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
            ITEST = FACOUT(2,ORDRE(POIF(BAS)))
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
         NVOIS(2,IEL) = IELP1
         NVOIS(3,IEL) = IELM1
   60 CONTINUE
C        ---   SUPPRESSION D'ANCIENS :
      IF ( NBFAC .LT. NBTET ) THEN
         DO 70 I=NBFAC+1,NBTET
            IEL = NDET(I)
            NSIMP(1,IEL) = 0
   70    CONTINUE
      END IF
      END
