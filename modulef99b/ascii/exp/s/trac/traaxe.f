      SUBROUTINE TRAAXE(IOPTRA,NUMERO,
     +     XMIO,YMIO,XMAO,YMAO,XMIF,YMIF,XMAF,YMAF,XMIM,YMIM,XMAM,YMAM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DU TRACE DES AXES X ET Y
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  IOPTRA  : CF TRAKOU
C  NUMERO  : NUMERO DE L'OBJET ( 1 A 10 )
C  XMIO..  : OBJET
C  XMIF..  : FENETRE
C  XMIM..  : MASQUE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE      INRIA 1987
C  ...................................................................
      DIMENSION RDATA(7)
      INTEGER IOPTRA(8),IDATA(6)
      CHARACTER*30 LEGX,LEGY,LEGCUR,TEXTE
      COMMON/ XPLAN  /PIN(3),TF(3,2)
      COMMON/ LEGEN2 /LEGX(10),LEGY(10),LEGCUR(20,10)
      COMMON/ TRGRAX /IDEFGR,IMODX,ITRACX,NBINTX,NBSUBX,XLONG,IFORMX,
     +                TAIXX,TAIXY,IQUAD
      COMMON/ TRGRAY /IMODY,ITRACY,NBINTY,NBSUBY,YLONG,IFORMY,
     +                TAIYX,TAIYY
C     ------------------------------------------------------------------
C     --------------   AXES        -------------------------------------
C     ------------------------------------------------------------------
      EPAIS = 0.2 * FLOAT( IOPTRA(2) ) 
      CALL THICK(EPAIS)
      CALL PUSH
      CALL PREPAR
      CALL MOV3TO(XMIO,YMIO,0.)
      CALL LIN3TO(XMAO,YMIO,0.)
      CALL LIN3TO(XMAO,YMAO,0.)
      CALL LIN3TO(XMIO,YMAO,0.)
      CALL LIN3TO(XMIO,YMIO,0.)
      CALL PULL
C     ------------------------------------------------------------------
C     --------------   AXE DES X ( GRADUATIONS ET LEGENDE )   ----------
C     ------------------------------------------------------------------
      CALL MASQU2(XMIF,XMAF,YMIF,YMAF) 
      DIFX = XMAF - XMIF
      DIFY = YMAF - YMIF 
      COEF = DIFX / DIFY
      CALL INIAX3
      XP1 = XMIF + ( XMIO - XMIM ) * ( XMAF - XMIF ) / ( XMAM - XMIM )
      YP1 = YMIF + ( YMIO - YMIM ) * ( YMAF - YMIF ) / ( YMAM - YMIM )
      XP2 = XMIF + ( XMAO - XMIM ) * ( XMAF - XMIF ) / ( XMAM - XMIM )
      YP2 = YP1
      PIN(1) = XP1
      PIN(2) = YP1
      PIN(3) = 0.
      TF(1,1) = XP2 - XP1
      TF(2,1) = 0.
      TF(3,1) = 0.
      TF(1,2) = 0.
      TF(2,2) = (XP2 - XP1) * (XP2 - XP1) + (YP2 - YP1) * (YP2 - YP1)
      TF(2,2) = SQRT( TF(2,2) )
      TF(3,2) = 0.
C     ---   AFFICHAGE DEBUT ET FIN DE L'AXE :
      RDATA(1) = XMIO
      RDATA(2) = XMAO
C     ---   POUR LES TIRETS :
      RDATA(3) = -1.
C     ---   TAILLE CARACTERES ( X ET Y ) :
      RDATA(4) = 1. * TAIXX
      RDATA(5) = 1. * TAIXY
C     ---   EPAISSEUR :
      RDATA(6) = EPAIS
C     ---   INTERVALLE ELEMENTAIRE :
      RDATA(7) = XLONG
C     ---   ECHELLE  :
      IDATA(1) = ITRACX
C     ---   ECRITURE VALEURS :
      IDATA(2) = IOPTRA(3)
C     ---   SUBDIVISION :
      IDATA(3) = IMODX
      IDATA(4) = NBINTX
      IDATA(5) = NBSUBX
C     ---   FORMAT :
      IDATA(6) = IFORMX
C     ---   PLACE LEGENDE :
      IPL = 1
C
      CALL PUSH
      CALL PREPAR
      IF ( IOPTRA(3) .EQ. 0 ) THEN
         ILEG  = 0
         ILONG = 1
C         J     = 1   OPTIM
      ELSE
         TEXTE = LEGX(NUMERO)
         DO 1 J=1,30
            IF ( TEXTE(J:J) .EQ. ' ' ) THEN
              DO 2 K = J ,30
               IF ( TEXTE(K:K) .NE. ' ' ) GOTO 1
    2         CONTINUE
              GOTO 3
            ENDIF
    1    CONTINUE
    3    CONTINUE
         ILONG =  J - 1
         ILEG  = ILONG
         ILONG = MAX(1,ILONG)
      END IF
      CALL AXEREF(RDATA,IDATA,ILEG,IPL,TEXTE(1:ILONG))
      CALL PULL
C     ------------------------------------------------------------------
C     --------------   AXE DES Y ( GRADUATIONS ET LEGENDE )  -----------
C     ------------------------------------------------------------------
      CALL INIAX3
      XP1 = XMIF + ( XMIO - XMIM ) * ( XMAF - XMIF ) / ( XMAM - XMIM )
      YP1 = YMIF + ( YMIO - YMIM ) * ( YMAF - YMIF ) / ( YMAM - YMIM )
      XP2 = XP1
      YP2 = YMIF + ( YMAO - YMIM ) * ( YMAF - YMIF ) / ( YMAM - YMIM )
      PIN(1) = XP1
      PIN(2) = YP1
      PIN(3) = 0.
      TF(1,1) = 0.
      TF(2,1) = YP2 - YP1
      TF(3,1) = 0.
      TF(1,2) =  (XP2 - XP1) * (XP2 - XP1) + (YP2 - YP1) * (YP2 - YP1)
      TF(1,2) =  - SQRT( TF(1,2) )
      TF(2,2) = 0.
      TF(3,2) = 0.
C
      RDATA(1) = YMIO
      RDATA(2) = YMAO
      RDATA(3) = 1.
      RDATA(4) = 1. * TAIYX * COEF
      RDATA(5) = 1. * TAIYY * COEF
      EPAIS = 0.2 * FLOAT( IOPTRA(2) )
      RDATA(6) = EPAIS
      RDATA(7) = YLONG
C
      IDATA(1) = ITRACY
      IF ( IOPTRA(3) .EQ. 0 ) THEN
          IDATA(2) = 0
      ELSE
         IDATA(2) = - 2
      END IF
      IDATA(3) = IMODY
      IDATA(4) = NBINTY
      IDATA(5) = NBSUBY
      IDATA(6) = IFORMY
C
      IPL = 7
      CALL PUSH
      CALL PREPAR
      IF ( IOPTRA(3) .EQ. 0 ) THEN
         ILEG  = 0
         ILONG = 1
C         J     = 1   OPTIM
      ELSE
         TEXTE = LEGY(NUMERO)
         DO 4 J=1,30
            IF ( TEXTE(J:J) .EQ. ' ' ) THEN
              DO 5 K = J ,30
               IF ( TEXTE(K:K) .NE. ' ' ) GOTO 4
    5         CONTINUE
              GOTO 6
            ENDIF
    4    CONTINUE
    6    CONTINUE
         ILONG = J - 1
         ILEG  = ILONG
         ILONG = MAX(1,ILONG)
      END IF
      CALL AXEREF(RDATA,IDATA,ILEG,IPL,TEXTE(1:ILONG))
      CALL PULL
      END
