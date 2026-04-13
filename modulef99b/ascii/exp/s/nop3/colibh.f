      SUBROUTINE COLIBH(M,NFNOPO,NINOPO,XYZ,IDECAR,NBPARE,XYZINT,IREF,
     +                  NDSDE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CREER LE MAILLAGE D'UN 'CUBE' : APPEL DE COLIB2
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M,NF(NI)NOPO : SUPER TABLEAU ET S.D.S. NOPO
C  XYZ(3,8)     : LES COORDONNEES DES 8 SOMMETS
C  IDECAR(12)   : CODE DE DECOUPAGE DES ARETES : 0 AUTOMATIQUE
C                  1 POINTS INTERMEDIAIRES DONNES
C  NBPARE(12)   : LE NOMBRE DE POINTS PAR ARETES (EXTREMITES EXCLUES)
C  XYZINT(3,*)  : LES COORDONNEES DES POINTS DES ARETES
C  IREF         : REFERENCE : 0 TOUT A 0
C                  1 : DE 1 A 26 , SOMMETS PUIS ARETES PUIS FACES
C                  ( UTILISER MODNOP APRES SI NECESSAIRE )
C  NDSDE        : NUMERO DU SOUS DOMAINE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE . INRIA 1985 .
C  ...................................................................
      DIMENSION XYZ(3,*),XYZINT(3,*),NARET(5,12),NTFR(6,6),NTRS(8),
     +          NTGRO(11,1),M(*),IDECAR( *),NBPARE( *),NUME(4,6)
      DATA NUME/ 1,4,3,2,  1,5,8,4,  1,2,6,5,  5,6,7,8,
     +           2,3,7,6,  3,4,8,7/
C     ------  DONNEES GENERALES  ------
      NDIMS  = 3
      NBS    = 8
      NA     = 12
      NBGRO  = 1
      NBFR   = 0
C     ------  LES REFERENCES   ------
      IF ( IREF .EQ. 0 ) THEN
C        ------   LES SOMMETS  ------
         DO 1 K=1,NBS
            NTRS(K) = 0
    1    CONTINUE
C        ------    LES ARETES  ------
         DO 2 K=1,NA
            NARET(5,K) = 0
    2    CONTINUE
      ELSE
C        ------   LES SOMMETS  ------
         DO 3 K=1,NBS
            NTRS(K) = K
    3    CONTINUE
C        ------    LES ARETES  ------
         DO 4 K=1,NA
            NARET(5,K) = K + NBS
    4    CONTINUE
C        ------     LES FACES  ------
         NBFR = 6
         DO 5 K=1,6
            NTFR(1,K) = K + NBS + NA
            NTFR(2,K) = 4
            DO 5 KK=1,4
               NTFR(KK+2,K) =  NUME(KK,K)
    5    CONTINUE
      END IF
C     ------  LE NOMBRE DE POINTS DES ARETES  ------
      DO 6 K=1,NA
         NARET(4,K) = NBPARE(K)
    6 CONTINUE
C     ------  LE MODE DE DECOUPAGE  ------
      DO 7 K=1,NA
         NARET(3,K) = IDECAR(K)
    7 CONTINUE
C     ------  LES EXTREMITES  ------
      DO 8 K=1,4
         NARET(1,K)   = K
         NARET(1,K+4) = K
         NARET(1,K+8) = K+4
         NARET(2,K)   = K+1
         NARET(2,K+4) = K+4
         NARET(2,K+8) = K+5
    8 CONTINUE
      NARET(2,4)  = 1
      NARET(2,12) = 5
C     ------  L' ELEMENT GROSSIER  ------
       NTGRO(1,1) = 7
       DO 9 J=1,8
          NTGRO(J+1,1) = J
    9 CONTINUE
      NTGRO(10,1) = 7
      NTGRO(11,1) = NDSDE
C
C     APPEL DU MODULE
C     ---------------
      CALL COLIB2(M,NFNOPO,NINOPO,NDIMS,NBS,NA,NBGRO,NBFR,
     +            XYZ,NTRS,NARET,XYZINT,NTFR,NTGRO)
      END
