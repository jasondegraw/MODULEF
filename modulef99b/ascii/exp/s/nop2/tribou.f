CPP        SUBROUTINE TRIBOU(FRONT,LFRO,NTACO,NCOMP,POICON,
        SUBROUTINE TRIBOU(FRONT,LFRO,POICON,
     +             NREFS,NREFA,NEWRES,NEWREA,
     +             NPP,NBRNOE,NBRINT,COORD,COOR,COORS,
     +             COORT,HLOCT,REFST,REFAT,
     +             GRONT,LGRO,NBRNEW,NPMAX) 
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : REMAILLAGE D'UN CONTOUR 
C ---
C IN :
C --
C FRONT(2,LFRO)        : SEGMENTS CONSTITUTIFS DU CONTOUR INITIAL
C POICON(NPP), NPP     : LE H DES NPP POINTS DE FRONT(2,*) 
C NREFS(*)             : REFERENCE DES POINTS DE FRONT(2.*)
C NREFA(*)             : REFERENCE DES ARETES DE FRONT(2.*)
C NBRNOE,NBRINT        : NOMBRE DE POINTS INITIAUX (CONTOUR ET 
C                        INTERIEUR)
C COORD(2.*)           : LES POINTS INTIAUX AVANT NORMALISATION 
C                        (INTERNES)
C COOR(2,*)            : LES POINTS INITIAUX 
C COORT(2,*)           : TAMPON DE COORDONNEES 
C HLOCT(*)             : TAMPON DE H 
C REFST(*),REFAT(*)    : TAMPON DE REFERENCES (POINTS, ARETES)
C OUT :
C ---
C COORS(2,*)           : LES POINTS EN SORTIE
C GRONT(2,LGRO)        : SEGMENTS CONSTITUTIFS DU CONTOUR FINAL 
C NEWRES(*)            : REFERENCE DES POINTS DE GRONT(2.*)
C NEWREA(*)            : REFERENCE DES ARETES DE GRONT(2.*)
CPP NTACO(NCOMP), NCOMP  : LES NCOMP COMPOSANTES DU CONTOUR
C NBRNEW               : VALEUR DE NBRNOE EN SORTIE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
C PROGRAMMEUR : PL G INRIA 1993
C ................................................................  
      COMMON /BOITEV/XMIN,XMAX,YMIN,YMAX,COEFI
      REAL PI
      PARAMETER ( PI = 3.141592 )
      PARAMETER ( IECHAN = 128)
CPP      INTEGER FRONT(2,LFRO),GRONT(2,LGRO),NTACO(NCOMP)
      INTEGER FRONT(2,LFRO),GRONT(2,LGRO)
      INTEGER NREFS(*),NREFA(*) 
      INTEGER NEWRES(*),NEWREA(*) 
      INTEGER TAMPON,TAMPO1,TAMPO2,DEBIC
      INTEGER DEBCOM,DEBLIG,FINLIG,DEBOLD,FINOLD
      INTEGER FININV,AVANT,APRES 
      REAL    POICON(NPP),COORD(2,*),COOR(2,*),COORS(2,NPMAX)
      REAL    COORT(2,*),HLOCT(*) 
      INTEGER REFST(*),REFAT(*)
      REAL DIST,LONG,XYIP(2),PIVOT(2)  
      REAL    ECHAN(2,IECHAN),HECHAN(IECHAN)
      INTEGER REFSAN(IECHAN),REFAAN(IECHAN)
      LOGICAL INVERS
      REAL COEFI(2,2)
C   
      NBPTAV = 0  
      PLAT = COS(2.*PI / 3.)
      RAP3   = 0.45 
      EPSR   = 1.E-06
C     
      DO 1 I=1,4 
         COORS(1,I) = COOR(1,I)
         COORS(2,I) = COOR(2,I)
    1 CONTINUE
      DO 2 I=1,LGRO 
         NEWRES(I) = 0
         NEWREA(I) = 0
    2 CONTINUE
C     
C     ---   COMPTEUR POINTS, COMPTEUR TABLEAU GRONT, 
C
      NBRNEW = 4 
      NBRNE4 = 0
C      
      IC     = 1 
      DEBCOM = 0 
      DEBIC  = IC 
      MCOMP  = 0 
C     ----------------------------------------------------
C     ------      RECHERCHE D'UNE COMPOSANTE        ------ 
C     ----------------------------------------------------
    3 CONTINUE 
         IF ( DEBCOM .EQ. 0 ) THEN 
C           ---   VERIFIER QUE IC EST FIXE : 
            IF ( IC .GE. LFRO ) THEN  
               GO TO 13
            END IF
            IS1 = FRONT(1,IC)
            IF ( NREFS(IS1-4) .GE. 0 ) THEN 
               WRITE(*,*) ' %% TRIBOU :  MAUVAIS DEBUT ',IS1,IC,LFRO
               WRITE(*,*) 'nref',NREFS(IS1-4)
               CALL TILT
            ELSE
               DEBCOM = IS1 
            END IF
         END IF
         IF ( IC .LE. LFRO ) THEN 
            IS1 = FRONT(1,IC)
            IS2 = FRONT(2,IC)
            IF ( IS2 .EQ. DEBCOM ) THEN
C               ---   FIN DE LA COMPOSANTE : 
                MCOMP = MCOMP + 1 
                AVANT  = IS1
                GO TO 4 
            END IF
            IC  = IC + 1
            GO TO 3 
         END IF 
C
         GO TO 13
C    
    4    CONTINUE 
C        --------------------------------------------------------------
C        ------      RECHERCHE D'UNE LIGNE DE CETTE COMPOSANTE   ------ 
C        -------------------------------------------------------------
         ISDEB  = 0
         ISFIN  = 0 
         IDEB   = 0
         IFIN   = 0 
         DEBOLD = 0
         FINOLD = 0
         DO  1234 I=DEBIC,LFRO
            IS1 = FRONT(1,I) 
            IS2 = FRONT(2,I) 
            IF ( NREFS(IS1-4) .LT. 0 ) THEN
               ISDEB = IS1 
               IDEB  = I
               IF ( ISDEB .NE. DEBCOM) THEN 
                  IAVANT =  FRONT(1,I-1)
               ELSE
                  IAVANT = AVANT
               END IF
            END IF
            IF ( NREFS(IS2-4) .LT. 0 ) THEN
               ISFIN = IS2 
               IFIN  = I 
               IF ( ISFIN .NE. DEBCOM ) THEN 
                  APRES  = FRONT(2,I+1) 
               ELSE
                  APRES  = FRONT(2,DEBIC) 
               END IF
            END IF 
            IF ( IDEB .NE. 0  .AND. IFIN .NE. 0 ) THEN 
C 
C              LONGUEUR DE LA LIGNE CARACTERISTIQUE :  
C              ------------------------------------
               LONG = 0.  
               hloc = 2**24  
               iss1 = front(1,ideb)
               iss2 = front(2,ifin)
               DO 5 J=IDEB,IFIN
                  IS1 = FRONT(1,J)
                  IS2 = FRONT(2,J) 
                  hloc = min(hloc,poicon(is1))
                  hloc = min(hloc,poicon(is2))
                  DIST = ( COOR(1,IS1) - COOR(1,IS2) ) ** 2
     +                 + ( COOR(2,IS1) - COOR(2,IS2) ) ** 2 
                  DIST = SQRT(DIST)
                  LONG = LONG + DIST
    5          CONTINUE 
C              ---   RESSOURCE POUR LA LIGNE ISS1, ISS2 :  NBRE
C               print *,' ligne ',iss1,iss2,' hloc long',hloc,long
               nbre = long / hloc
C               print *,' ligne ',iss1,iss2,' hloc long',hloc,long,nbre 
C              print *,' nbrnew ',nbrnew
C
C              ECHANTILLONAGE DE CETTE LIGNE : 
C              -----------------------------
               IF ( ISDEB .GT. ISFIN ) THEN
                  INVERS = .TRUE.
C                 ---   LE POINT AVANT : 
                  IS1        = APRES
                  K          =  1 
                  COORT(1,K) = COOR(1,IS1)
                  COORT(2,K) = COOR(2,IS1) 
                  HLOCT(K)   = POICON(IS1) 
C                 ---   LES POINTS DE CONTROLE :
                  DO 6 J=IFIN,IDEB,-1
                     IS1        = FRONT(2,J) 
                     IS2        = FRONT(1,J) 
                     K          = K + 1 
                     COORT(1,K) = COOR(1,IS1)
                     COORT(2,K) = COOR(2,IS1)
                     HLOCT(K)   = POICON(IS1)
                     REFST(K)   = NREFS(IS1-4)
                     REFAT(K)   = NREFA(IS2-4)
    6             CONTINUE
                  IS1        = FRONT(1,IDEB)
                  K          = K + 1 
                  COORT(1,K) = COOR(1,IS1)
                  COORT(2,K) = COOR(2,IS1)
                  HLOCT(K)   = POICON(IS1)
                  REFST(K)   = NREFS(IS1-4)
C                 ---   LE POINT APRES :
                  IS1        = IAVANT
                  K          = K + 1 
                  COORT(1,K) = COOR(1,IS1)
                  COORT(2,K) = COOR(2,IS1) 
                  HLOCT(K)   = POICON(IS1)
               ELSE
                  INVERS = .FALSE.
C                 ---   LE POINT AVANT : 
                  IS1        = IAVANT
                  K          = 1 
                  COORT(1,K) = COOR(1,IS1)
                  COORT(2,K) = COOR(2,IS1)
                  HLOCT(K)   = POICON(IS1)
C                 ---   LES POINTS DE CONTROLE :
                  DO 7 J=IDEB,IFIN 
                     IS1        = FRONT(1,J) 
                     K          = K + 1 
                     COORT(1,K) = COOR(1,IS1)
                     COORT(2,K) = COOR(2,IS1)
                     HLOCT(K)   = POICON(IS1)
                     REFST(K)   = NREFS(IS1-4)
                     REFAT(K)   = NREFA(IS1-4)
    7             CONTINUE
                  IS1        = FRONT(2,IFIN) 
                  K          = K + 1 
                  COORT(1,K) = COOR(1,IS1)
                  COORT(2,K) = COOR(2,IS1)
                  HLOCT(K)   = POICON(IS1)
                  REFST(K)   = NREFS(IS1-4)
C                 ---   LE POINT APRES :
                  IS1        = APRES
                  K          = K + 1 
                  COORT(1,K) = COOR(1,IS1)
                  COORT(2,K) = COOR(2,IS1) 
                  HLOCT(K)   = POICON(IS1)
               END IF 
C              ------      POINTS ANGULEUX      ------
               CALL ANGVEC(
     +                 COORT(1,1),COORT(1,2),COORT(1,3),ANG) 
               IF ( ANG .GE. PLAT ) THEN 
                  COORT(1,1) = 2.*COORT(1,2) - COORT(1,3)
                  COORT(2,1) = 2.*COORT(2,2) - COORT(2,3)
               END IF
               CALL ANGVEC(
     +                 COORT(1,K-2),COORT(1,K-1),COORT(1,K),ANG) 
               IF ( ANG .GE. PLAT ) THEN 
                  COORT(1,K) = 2.*COORT(1,K-1) - COORT(1,K-2)
                  COORT(2,K) = 2.*COORT(2,K-1) - COORT(2,K-2)
                END IF
               CALL CATMUL(COORT,HLOCT,REFST,REFAT,K-2,2,
     +                      ECHAN,HECHAN,REFSAN,REFAAN,IECHAN,NBECHA)
C              
               IP   = 0
               KDEB = 1
               KFIN = NBECHA - 1 
C              ---------------------------------------------- 
C              ------   DEBUT REPORT TEMPORAIRE BETE   ------  
               NBRNEW = NBRNEW + 1
               IF ( NBRNEW .GT. LGRO ) THEN  
                  WRITE (*,*) ' TRIBOU : PLUS DE PLACE (1) ' 
                  CALL TILT
               END IF 
               COORS(1,NBRNEW) = ECHAN(1,1)
               COORS(2,NBRNEW) = ECHAN(2,1) 
               NEWRES(NBRNEW-4)  = REFSAN(1)
               NEWREA(NBRNEW-4)  = REFAAN(1)
C
               IF ( DEBOLD .EQ. 0 ) INICOM = NBRNEW 
C
               DEBLIG = NBRNEW
C              ------   FIN REPORT   ------------------------  
C              ----------------------------------------------
               WEICON   = HECHAN(1)
               PIVOT(1) = ECHAN(1,1)
               PIVOT(2) = ECHAN(2,1) 
               IPIVOT = 0
C              ON CHERCHE SUR ECHAN LA VALEUR WEICON : 
    9          CONTINUE
               DO 8 K=KDEB,KFIN  
                  IF ( IPIVOT .EQ. K ) THEN  
                     DIST = 0.
                  ELSE
                     DIST = SQRT( ( PIVOT(1) - ECHAN(1,K) )**2 
     +                    +       ( PIVOT(2) - ECHAN(2,K) )**2 )
                  END IF
                  HK1 = SQRT( ( PIVOT(1) - ECHAN(1,K+1) )**2 
     +                +       ( PIVOT(2) - ECHAN(2,K+1) )**2 )
                  IF ( WEICON .GE. DIST .AND. WEICON .LT. HK1 ) THEN 
                     IF ( IPIVOT .EQ. K ) THEN
                       DIST = SQRT( ( PIVOT(1) - ECHAN(1,K) )**2 
     +                      +       ( PIVOT(2) - ECHAN(2,K) )**2 )
                       ALPHA = ( DIST + WEICON ) /  
     +                         SQRT( (ECHAN(1,K+1)-ECHAN(1,K))**2
     +                            +  (ECHAN(2,K+1)-ECHAN(2,K))**2 )
                     ELSE
                       ALPHA = (WEICON - DIST) / (HK1 - DIST )
                     ENDIF
                     IP = IP + 1  
                     IF ( ALPHA .LT. EPSR ) THEN
                        ALPHA = 0.
                     ELSE IF ( ALPHA .GT. 1. - EPSR ) THEN
                        ALPHA = 1.
                     END IF
                     XYIP(1) =  ECHAN(1,K) 
     +                       - ALPHA * (ECHAN(1,K) - ECHAN(1,K+1))
                     XYIP(2) =  ECHAN(2,K) 
     +                       - ALPHA * (ECHAN(2,K) - ECHAN(2,K+1)) 
                     WEICON  = HECHAN(K) 
     +                       - ALPHA * (HECHAN(K) - HECHAN(K+1)) 
C                    ---------------------------------------------- 
C                    ------   DEBUT REPORT TEMPORAIRE BETE   ------  
                     NBRNEW = NBRNEW + 1 
                     IF ( NBRNEW .GT. LGRO ) THEN  
                         WRITE (*,*) ' TRIBOU : PLUS DE PLACE (2) '
                         CALL TILT
                     END IF 
                     COORS(1,NBRNEW)   = XYIP(1)
                     COORS(2,NBRNEW)   = XYIP(2)
                     IF ( ALPHA .EQ. 0. ) THEN
                        NEWRES(NBRNEW-4)    = REFSAN(K)
                     ELSE IF ( ALPHA .EQ. 1. ) THEN
                        NEWRES(NBRNEW-4)    = REFSAN(K+1)
                     ELSE
                        NEWRES(NBRNEW-4)    = REFAAN(K)
                     END IF 
                     NEWREA(NBRNEW-4)  = REFAAN(K)
C                    ------   FIN REPORT   ------------------------  
C                    ----------------------------------------------
                     KDEB   = K 
                     IPIVOT = K 
                     PIVOT(1) = XYIP(1)
                     PIVOT(2) = XYIP(2) 
                     GO TO 9
                  END IF
    8          CONTINUE
C              ---   LIGNE TRAITEE : ON REGARDE LE DERNIER POINT :
               IF ( .NOT. INVERS ) THEN
                  IS2    = FRONT(2,IFIN)
               ELSE
                  IS2 = FRONT(1,IDEB) 
               END IF  
               WEICON = POICON(IS2) 
               DIST   =  SQRT( ( COOR(1,IS2) - XYIP(1) ) **2 
     +                +        ( COOR(2,IS2) - XYIP(2) ) **2 )
               IF ( DIST .LT.   RAP3 * WEICON ) THEN 
                  NBRNEW = NBRNEW - 1
               END IF 
C
               FINLIG = NBRNEW
C              --------------------------------------------------------
C              ------      DEBUT REPORT  EFFECTIF  --------------------
C              -------------------------------------------------------- 
               IF ( INVERS ) THEN  
C                 ------      UNE   INVERSION      ------
C
                  NBRNEW = NBRNEW + 1 
                  FININV = NBRNEW
                  IF ( NBRNEW .GT. LGRO ) THEN  
                      WRITE (*,*) ' TRIBOU : PLUS DE PLACE (13) ' 
                      CALL TILT
                  END IF 
                  COORS(1,NBRNEW)   = COOR(1,IS2)
                  COORS(2,NBRNEW)   = COOR(2,IS2)
                  NEWRES(NBRNEW-4)  = NREFS(IS2-4)
                  NBRE  =  FINLIG - DEBLIG  + 1 
                  INDIC = FINLIG 
                  JJ    = DEBLIG
                  DO 10 J=1,NBRE/2
                     XTAMP1        = COORS(1,INDIC)
                     XTAMP2        = COORS(2,INDIC) 
                     TAMPO1         = NEWRES(INDIC-4)
                     TAMPO2         = NEWREA(INDIC-4)
                     COORS(1,INDIC) = COORS(1,JJ) 
                     COORS(1,JJ)    = XTAMP1 
                     NEWRES(INDIC-4)  = NEWRES(JJ-4)
                     NEWRES(JJ-4)     = TAMPO1
                     NEWREA(INDIC-4)  = NEWREA(JJ-4)
                     NEWREA(JJ-4)     = TAMPO2  
                     COORS(2,INDIC) = COORS(2,JJ)
                     COORS(2,JJ)    = XTAMP2 
                     INDIC          = INDIC - 1 
                     JJ             = JJ    + 1
   10             CONTINUE
                  NBRNEW = NBRNEW - 1 
                  TAMPON = FINLIG
                  FINLIG = DEBLIG
                  DEBLIG = TAMPON 
               ELSE
C              ---------------------------------------
C              ------      PAS D'INVERSION      ------ 
C              ---------------------------------------
                  IF ( DEBOLD .NE. 0 ) THEN  
                     DO 11 K=DEBLIG,FINLIG-1 
                        COORS(1,K) = COORS(1,K+1)
                        COORS(2,K) = COORS(2,K+1) 
                        NEWRES(K-4)  = NEWRES(K+1-4)
                        NEWREA(K-4)  = NEWREA(K+1-4)
   11                CONTINUE
                     NBRNEW = NBRNEW - 1 
                  END IF 
               END IF 
C              ------------------------------
C              ---   POURSUITE STANDARD   ---  
C              ------------------------------
               IF ( ISFIN .NE. DEBCOM ) THEN 
C                 ---  ON RESTE SUR LA COMPOSANTE :
                  NBRNEW = NBRNEW + 1
                  COORS(1,NBRNEW)   = COOR(1,IS2)
                  COORS(2,NBRNEW)   = COOR(2,IS2)
                  NEWRES(NBRNEW-4)    = NREFS(IS2-4)
                  NEWREA(NBRNEW-4)    = NREFA(IS2-4)
                  FINLIG            = NBRNEW  
               ELSE 
C                 ---  ON CHANGE DE COMPOSANTE :
                  NBRNEW = NBRNEW - 1 
                  FINLIG = NBRNEW  
                  IC = IC + 1
CPP                  NTACO(MCOMP) = NBRNEW - 4 
C                 -----------------------------------------------
C                 ------   ON ETABLIT GRONT  POUR LA COMPOSANTE : 
C                 ----------------------------------------------- 
CPP                  LONCOM = NTACO(MCOMP)
                  LONCOM = NBRNEW - 4 - NBPTAV
CPP                  IF ( MCOMP .GT. 1 ) THEN  
CPP                     LONCOM = LONCOM - NTACO(MCOMP-1)
CPP                  END IF
                  NBPTAV = NBRNEW - 4
                  DO 12 KK=1,LONCOM 
                     GRONT(1,KK+NBRNE4) = INICOM + KK - 1  
                     GRONT(2,KK+NBRNE4) = GRONT(1,KK+NBRNE4) + 1 
   12             CONTINUE
                  NBRNE4 = NBRNE4 + LONCOM 
                  GRONT(2,NBRNE4) = INICOM  
                  DEBIC  = IC
                  DEBCOM = 0
                  GO TO 3 
               END IF
               DEBOLD = DEBLIG
               FINOLD = FINLIG
C              --------------------------------------------------------
C              ------      FIN  REPORT       --------------------------
C              --------------------------------------------------------
               ISDEB = 0
               ISFIN = 0  
               IDEB  = 0
               IFIN  = 0 
            END IF 
1234      CONTINUE
C
   13 CONTINUE
C            
      IF ( NBRINT .NE. 0 ) THEN 
         DO 14 I=1,NBRINT
            COORS(1,NBRNEW+I) =  COEFI(1,1)*COORD(1,NBRNOE+I) 
     +                         + COEFI(2,1)
            COORS(2,NBRNEW+I) =  COEFI(1,2)*COORD(2,NBRNOE+I) 
     +                         + COEFI(2,2)
CPP MODIFICATION DE LA REFERENCE DES POINTS INTERNES
C   AFIN QU"ELLE SOIT OK
            NEWRES(NBRNEW+I-4)= NREFS(NBRNOE+I)
   14    CONTINUE
      END IF 
      DO 15 I=1,8 
           COORS(1,NBRNEW+NBRINT+I) = COOR(1,NBRNOE+NBRINT+I+4)
           COORS(2,NBRNEW+NBRINT+I) = COOR(2,NBRNOE+NBRINT+I+4)
   15 CONTINUE
      NBRNEW = NBRNEW - 4 
C     ------      RETABLIR NTACO      ------  
c      IF ( MCOMP .GT. 1 ) THEN
c         DO 16 K=MCOMP,2,-1
c            NTACO(K) = NTACO(K) - NTACO(K-1)
c   16    CONTINUE
c      END IF
C
CPP      NCOMP = MCOMP
      END
