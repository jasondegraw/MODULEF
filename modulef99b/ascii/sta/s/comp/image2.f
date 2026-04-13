      SUBROUTINE IMAGE2(M,XM,XMIN,XMAX,YMIN,YMAX,SIJ,IMACRO,IPASS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT: RESTAURATION DE LA S.D. NOPO ET DES MICROCONTRAINTES
C  ---
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*),XM(*)
      DIMENSION NZNOPO(19),NELE(9)
      DOUBLE PRECISION AS(6),DLAM(3)
      COMMON/TRACMO/LARET,TTARET(4,2000),COOR4(2,1000),XMI,XMA,YMI,YMA
      COMMON /MICROS/NE,NNOEU,IANCGE,IAXEL,IAYEL,IAS11,IAS22,IAS33,
     &               IAS23,IAS13,IAS12,IAXFP,IAYFP,IAFXYZ,
     &               IAMICR,VMIN(7,8),VMAX(7,8)
      REAL COOR4,XMI,XMA,YMI,YMA
      INTEGER LARET,TTARET
      REAL XMIN, XMAX, YMIN, YMAX, VMIN , VMAX , SIJ(6)
      INTEGER MACRO, MICRO, IMACRO
C       
      IMP=IINFO('IMPRIMANTE')
      IF(IPASS. EQ. 1) THEN
C ------------------------------------------------------------------
C ---   LECTURE DE LA SD.NOPO
C ------------------------------------------------------------------
        CALL TRUNIT (NFNOPO)
        NINOPO = 1
        CALL OUVRIR(NFNOPO,'SDNOPO','OLD,UNFORMATTED',0,IOSTAT)
C       ---  RESTITUER LA SD NOPO :
        CALL SDREST(M,'NOPO',NFNOPO,NINOPO,NZNOPO,19,NCNOPO,ICNOPO)
        IAN2 = M(ICNOPO + 8 )
        IAN4 = M(ICNOPO + 14 )
        IAN5 = M(ICNOPO + 17 )
C       ---   MIN ET MAX DE L'OBJET
        XMI =   RINFO('GRAND')
        XMA = - XMI
        YMI =   XMI
        YMA = - YMI
        NP     = M( IAN2 + 21 )
        DO 1 J=1,NP
          COOR4(1,J) =  XM( IAN4 + 2 * ( J - 1 )     )
          COOR4(2,J) =  XM( IAN4 + 2 * ( J - 1 ) + 1 )
          XMI = MIN( XMI , COOR4(1,J) )
          YMI = MIN( YMI , COOR4(2,J) )
          XMA = MAX( XMA , COOR4(1,J) )
          YMA = MAX( YMA , COOR4(2,J) )
 1      CONTINUE
C       ---   CONSTRUIRE LES ARETES
        NCOPNP = M( IAN2 + 3 )
        NE     = M( IAN2 + 4 )
C       ---   LE NOM DU TABLEAU FLAGANT LES POINTS DU CONTOUR :
        CALL READRE(1,'FLAG',IAFLAG,     NP,M,NRET)
C       ---   PLACE MAXI DISPONIBLE :
        CALL MAXTAM(M,IAD,LONG)
        LONGUE = ( LONG - 10 ) / 6
C       ---   LE NOM DU TABLEAU DES ARETES DE L'OBJET :
        CALL READRE(1,'ARET',IAD,4*LONGUE,M,NRET)
C       ---   LE NOM DU TABLEAU CRITER(LONG,2) :
        CALL READRE(1,'XTRI',ITRI, 2*LONGUE,M,NRET)
C       --- LES ARETES ---
        CALL CONSAR(NE,NP,NCOPNP,NELE,M(IAN5),M(IAN5),M(ITRI),
     &              M(IAD),LONGUE,LARET,M(IAFLAG),'NOPO')
        CALL TUER('XTRI',M)
        CALL TUER('FLAG',M)
        CALL READRE(1,'ARET',IAD,4*LARET,M,NRET)
        IARET = IAD
C       --- REMPLIR LE COMMON TRACMO ( TRIANGULATION )
        IN = 0
        DO 3 J=1,LARET
          DO 2 I=1,4
            TTARET(I,J) = M(IARET+IN)
            IN = IN + 1
 2        CONTINUE
 3      CONTINUE
        CALL TUER('ARET',M)
C ---   EXTREMAS DE L'OBJET
        XMIN = XMI
        YMIN = YMI
        XMAX = XMA
        YMAX = YMA
C ---------------------------------------------------------
C --- READ DES MICROCONTRAINTES ASSOCIEES AUX 6 MACROS ELEMENTAIRES
C ---------------------------------------------------------
        CALL TRUNIT(NFIC)
        CALL OUVRIR(NFIC,'SDVIS2','OLD,UNFORMATTED',0,IOSTAT)
        REWIND(NFIC)
        READ(NFIC) NE,NNOEU
        NTRI = M( IAN2 + 7 )
        NQUA = M( IAN2 + 8 )
        LONG = 3*NTRI + 4*NQUA
        CALL READRE(1,'NCGE',IANCGE,NE,M,NRET)
        CALL READRE(2,':XEL',IAXEL,LONG,M,NRET)
        CALL READRE(2,':YEL',IAYEL,LONG,M,NRET)
        CALL READRE(2,':S11',IAS11,NE*8,M,NRET)
        CALL READRE(2,':S22',IAS22,NE*8,M,NRET)
        CALL READRE(2,':S33',IAS33,NE*8,M,NRET)
        CALL READRE(2,':S23',IAS23,NE*8,M,NRET)
        CALL READRE(2,':S13',IAS13,NE*8,M,NRET)
        CALL READRE(2,':S12',IAS12,NE*8,M,NRET)
C       -- COORDONNEES
        CALL READRE(2,':XFP',IAXFP,NNOEU,M,NRET)
        CALL READRE(2,':YFP',IAYFP,NNOEU,M,NRET)
C       --- FORCES D'INTERFACE
        CALL READRE(2,':FIN',IAFINT,NNOEU*3*6,M,NRET)
C       --- BOUCLE SUR LES 6 MACROCONTRAINTES ELEMENTAIRES
        INX = IAXEL-1
        INY = IAYEL-1
        DO 6 MACRO = 1 , 6
          DO 8 MICRO = 1 , 8
            VMIN(MACRO,MICRO) = RINFO('GRAND')
            VMAX(MACRO,MICRO) = RINFO('PETIT')
 8        CONTINUE
          IF(MACRO .EQ. 1) THEN
            IS = IAS11
          ELSE IF(MACRO .EQ. 2) THEN
            IS = IAS22
          ELSE IF(MACRO .EQ. 3) THEN
            IS = IAS33
          ELSE IF(MACRO .EQ. 4) THEN
            IS = IAS23
          ELSE IF(MACRO .EQ. 5) THEN
            IS = IAS13
          ELSE IF(MACRO .EQ. 6) THEN
            IS = IAS12
          END IF
          DO 4 K = 1 , NE
            IF(MACRO .EQ. 1) THEN
              READ(NFIC) M(IANCGE+K-1),( XM(INX+II),XM(INY+II),
     &        II = 1,M(IANCGE+K-1) ), XM(IS+K-1),XM(IS+NE+K-1),
     &        XM(IS+2*NE+K-1),XM(IS+3*NE+K-1),XM(IS+4*NE+K-1),
     &        XM(IS+5*NE+K-1)
              INX = INX + M(IANCGE+K-1)
              INY = INY + M(IANCGE+K-1)
            ELSE
              READ(NFIC) XM(IS+K-1),XM(IS+NE+K-1),XM(IS+2*NE+K-1),
     &                   XM(IS+3*NE+K-1),XM(IS+4*NE+K-1),XM(IS+5*NE+K-1)
            END IF
C           VALEURS PROPRE ; TRESCA ET VON MISES.
            AS(1) = XM(IS+K-1)
            AS(2) = XM(IS+5*NE+K-1)
            AS(3) = XM(IS+NE+K-1)
            AS(4) = XM(IS+4*NE+K-1)
            AS(5) = XM(IS+3*NE+K-1)
            AS(6) = XM(IS+2*NE+K-1)
            CALL VAM3DD(AS,DLAM,IRES)
            IF(IRES .NE. 0) THEN     
              WRITE(IMP,*)' IMAGE2 : VALEUR PROPRE COMPLEXE'
              STOP
            END IF
            XM(IS+6*NE+K-1) = MAX( ABS(DLAM(1)-DLAM(2)),
     +                             ABS(DLAM(1)-DLAM(3)),
     +                             ABS(DLAM(3)-DLAM(2)) )
            XM(IS+7*NE+K-1) = SQRT( (DLAM(1)-DLAM(2))**2 +
     +                              (DLAM(1)-DLAM(3))**2 +
     +                              (DLAM(3)-DLAM(2))**2 ) * 1./SQRT(2.)
C           --- EXTREMAS DES 6 MICONTRAINTES ASSOCIEES A MACRO
            VMIN(MACRO,1) = MIN( VMIN(MACRO,1),XM(IS     +K-1) )
            VMIN(MACRO,2) = MIN( VMIN(MACRO,2),XM(IS+  NE+K-1) )
            VMIN(MACRO,3) = MIN( VMIN(MACRO,3),XM(IS+2*NE+K-1) )
            VMIN(MACRO,4) = MIN( VMIN(MACRO,4),XM(IS+3*NE+K-1) )
            VMIN(MACRO,5) = MIN( VMIN(MACRO,5),XM(IS+4*NE+K-1) )
            VMIN(MACRO,6) = MIN( VMIN(MACRO,6),XM(IS+5*NE+K-1) )
            VMIN(MACRO,7) = MIN( VMIN(MACRO,7),XM(IS+6*NE+K-1) )
            VMIN(MACRO,8) = MIN( VMIN(MACRO,8),XM(IS+7*NE+K-1) )
C
            VMAX(MACRO,1) = MAX( VMAX(MACRO,1),XM(IS     +K-1) )
            VMAX(MACRO,2) = MAX( VMAX(MACRO,2),XM(IS+  NE+K-1) )
            VMAX(MACRO,3) = MAX( VMAX(MACRO,3),XM(IS+2*NE+K-1) )
            VMAX(MACRO,4) = MAX( VMAX(MACRO,4),XM(IS+3*NE+K-1) )
            VMAX(MACRO,5) = MAX( VMAX(MACRO,5),XM(IS+4*NE+K-1) )
            VMAX(MACRO,6) = MAX( VMAX(MACRO,6),XM(IS+5*NE+K-1) )
            VMAX(MACRO,7) = MAX( VMAX(MACRO,7),XM(IS+6*NE+K-1) )
            VMAX(MACRO,8) = MAX( VMAX(MACRO,8),XM(IS+7*NE+K-1) )
 4        CONTINUE
C ---------------------------------------------------------
C --- READ DES FORCES D'INTERFACE ASSOCIEES AUX 6 MACROS ELEMENTAIRES
C ---------------------------------------------------------
          IAFXYZ = IAFINT + 3 * NNOEU * (MACRO-1)
          DO 5 K = 1 , NNOEU
            IF(MACRO .EQ. 1) THEN
              READ(NFIC) XM(IAXFP+K-1),XM(IAYFP+K-1),XM(IAFXYZ+3*(K-1)),
     +                   XM(IAFXYZ+3*(K-1)+1),XM(IAFXYZ+3*(K-1)+2)
CCC              READ(NFIC) XM(IAXFP+K-1),XM(IAYFP+K-1),XM(IFX+K-1),
CCC     &                   XM(IFY+K-1),XM(IFZ+K-1)
            ELSE
              READ(NFIC) XM(IAFXYZ+3*(K-1)),
     +                   XM(IAFXYZ+3*(K-1)+1),XM(IAFXYZ+3*(K-1)+2)
CCC              READ(NFIC) XM(IFX+K-1),XM(IFY+K-1),XM(IFZ+K-1)
            END IF
 5        CONTINUE
 6      CONTINUE
C
      END IF
C ---------------------------------------------------------
C  ---  MACROCONTRAINTE ET FORCES D'INTERFACE
C ---------------------------------------------------------
      IF (IMACRO .LE. 6) THEN
        DO 66 I = 1 , 6
          SIJ(I) = 0.
 66     CONTINUE
      END IF
      CALL TROUVE(ITYPE,':FIN',IAFINT,LONG,NRET,M)
      IAFXYZ = IAFINT + 3 * NNOEU * (IMACRO-1)
      IF(IMACRO .EQ. 1) THEN
        IAMICR = IAS11
        SIJ(1) = 100.
      ELSEIF(IMACRO .EQ. 2) THEN
        IAMICR = IAS22
        SIJ(2) = 100.
      ELSEIF(IMACRO .EQ. 3) THEN
        IAMICR = IAS33
        SIJ(3) = 100.
      ELSEIF(IMACRO .EQ. 4) THEN
        IAMICR = IAS23
        SIJ(4) = 100.
      ELSEIF(IMACRO .EQ. 5) THEN
        IAMICR = IAS13
        SIJ(5) = 100.
      ELSEIF(IMACRO .EQ. 6) THEN
        IAMICR = IAS12
        SIJ(6) = 100.
      ELSEIF(IMACRO .EQ. 7) THEN
C       -- FORCES D'INTERFACE (COMBINAISON LINEAIRE)
        CALL READRE(2,':FOR',IAFXYZ,NNOEU*3,M,NRET)
        DO 88 I = 1 , NNOEU
            K = IAFXYZ + 3 * (I - 1)
            XM(K    ) = ( XM( IAFINT +            I-1 ) * SIJ(1)
     +                +   XM( IAFINT +  3*NNOEU + I-1 ) * SIJ(2)
     +                +   XM( IAFINT +  6*NNOEU + I-1 ) * SIJ(3)
     +                +   XM( IAFINT +  9*NNOEU + I-1 ) * SIJ(4)
     +                +   XM( IAFINT + 12*NNOEU + I-1 ) * SIJ(5)
     +                +   XM( IAFINT + 15*NNOEU + I-1 ) * SIJ(6) )/100.
            XM(K + 1) = ( XM( IAFINT+             I-1 ) * SIJ(1)
     +                +   XM( IAFINT +  3*NNOEU + I-1 ) * SIJ(2)
     +                +   XM( IAFINT +  6*NNOEU + I-1 ) * SIJ(3)
     +                +   XM( IAFINT +  9*NNOEU + I-1 ) * SIJ(4)
     +                +   XM( IAFINT + 12*NNOEU + I-1 ) * SIJ(5)
     +                +   XM( IAFINT + 15*NNOEU + I-1 ) * SIJ(6) )/100.
            XM(K + 2) = ( XM( IAFINT +            I-1 ) * SIJ(1)
     +                +   XM( IAFINT +  3*NNOEU + I-1 ) * SIJ(2)
     +                +   XM( IAFINT +  6*NNOEU + I-1 ) * SIJ(3)
     +                +   XM( IAFINT +  9*NNOEU + I-1 ) * SIJ(4)
     +                +   XM( IAFINT + 12*NNOEU + I-1 ) * SIJ(5)
     +                +   XM( IAFINT + 15*NNOEU + I-1 ) * SIJ(6) )/100.
 88     CONTINUE
C       -- MICROCONTRAINTES (COMBINAISON LINEAIRE)
        CALL READRE(2,':SOL',IAMICR,NE*6,M,NRET)
        DO 99 I = 1 , NE
          XM(IAMICR+I-1) =
     &    XM(IAS11+I-1)*SIJ(1)/100. + XM(IAS22+I-1)*SIJ(2)/100.
     &    + XM(IAS33+I-1)*SIJ(3)/100. + XM(IAS23+I-1)*SIJ(4)/100.
     &    + XM(IAS13+I-1)*SIJ(5)/100. + XM(IAS12+I-1)*SIJ(6)/100.
            XM(IAMICR+I-1+NE) =
     &      XM(IAS11+I-1+NE)*SIJ(1)/100. + XM(IAS22+I-1+NE)*SIJ(2)/100.
     &    + XM(IAS33+I-1+NE)*SIJ(3)/100. + XM(IAS23+I-1+NE)*SIJ(4)/100.
     &    + XM(IAS13+I-1+NE)*SIJ(5)/100. + XM(IAS12+I-1+NE)*SIJ(6)/100.
            XM(IAMICR+I-1+2*NE) =
     &   XM(IAS11+I-1+2*NE)*SIJ(1)/100. + XM(IAS22+I-1+2*NE)*SIJ(2)/100.
     & + XM(IAS33+I-1+2*NE)*SIJ(3)/100. + XM(IAS23+I-1+2*NE)*SIJ(4)/100.
     & + XM(IAS13+I-1+2*NE)*SIJ(5)/100. + XM(IAS12+I-1+2*NE)*SIJ(6)/100.
         XM(IAMICR+I-1+3*NE) =
     &   XM(IAS11+I-1+3*NE)*SIJ(1)/100. + XM(IAS22+I-1+3*NE)*SIJ(2)/100.
     & + XM(IAS33+I-1+3*NE)*SIJ(3)/100. + XM(IAS23+I-1+3*NE)*SIJ(4)/100.
     & + XM(IAS13+I-1+3*NE)*SIJ(5)/100. + XM(IAS12+I-1+3*NE)*SIJ(6)/100.
            XM(IAMICR+I-1+4*NE) =
     &   XM(IAS11+I-1+4*NE)*SIJ(1)/100. + XM(IAS22+I-1+4*NE)*SIJ(2)/100.
     & + XM(IAS33+I-1+4*NE)*SIJ(3)/100. + XM(IAS23+I-1+4*NE)*SIJ(4)/100.
     & + XM(IAS13+I-1+4*NE)*SIJ(5)/100. + XM(IAS12+I-1+4*NE)*SIJ(6)/100.
         XM(IAMICR+I-1+5*NE) =
     &   XM(IAS11+I-1+5*NE)*SIJ(1)/100. + XM(IAS22+I-1+5*NE)*SIJ(2)/100.
     & + XM(IAS33+I-1+5*NE)*SIJ(3)/100. + XM(IAS23+I-1+5*NE)*SIJ(4)/100.
     & + XM(IAS13+I-1+5*NE)*SIJ(5)/100. + XM(IAS12+I-1+5*NE)*SIJ(6)/100.
C         VALEURS PROPRE ; TRESCA ET VON MISES.
          AS(1) = XM(IAMICR+I-1)
          AS(2) = XM(IAMICR+5*NE+I-1)
          AS(3) = XM(IAMICR+NE+I-1)
          AS(4) = XM(IAMICR+4*NE+I-1)
          AS(5) = XM(IAMICR+3*NE+I-1)
          AS(6) = XM(IAMICR+2*NE+I-1)
          CALL VAM3DD(AS,DLAM)
          XM(IAMICR+6*NE+I-1) = MAX( ABS(DLAM(1)-DLAM(2)),
     +                               ABS(DLAM(1)-DLAM(3)),
     +                               ABS(DLAM(3)-DLAM(2)) )
          XM(IAMICR+7*NE+I-1) = SQRT( (DLAM(1)-DLAM(2))**2 +
     +                                (DLAM(1)-DLAM(3))**2 +
     +                             (DLAM(3)-DLAM(2))**2 ) * 1./SQRT(2.)
          VMIN(7,1) = MIN( VMIN(7,1),XM(IAMICR+I-1))
          VMIN(7,2) = MIN( VMIN(7,2),XM(IAMICR+I-1+NE))
          VMIN(7,3) = MIN( VMIN(7,3),XM(IAMICR+I-1+NE*2))
          VMIN(7,4) = MIN( VMIN(7,4),XM(IAMICR+I-1+NE*3))
          VMIN(7,5) = MIN( VMIN(7,5),XM(IAMICR+I-1+NE*4))
          VMIN(7,6) = MIN( VMIN(7,6),XM(IAMICR+I-1+NE*5))
          VMIN(7,7) = MIN( VMIN(7,7),XM(IAMICR+I-1+NE*6))
          VMIN(7,8) = MIN( VMIN(7,7),XM(IAMICR+I-1+NE*7))
C
          VMAX(7,1) = MAX( VMAX(7,1),XM(IAMICR+I-1))
          VMAX(7,2) = MAX( VMAX(7,2),XM(IAMICR+I-1+NE))
          VMAX(7,3) = MAX( VMAX(7,3),XM(IAMICR+I-1+NE*2))
          VMAX(7,4) = MAX( VMAX(7,4),XM(IAMICR+I-1+NE*3))
          VMAX(7,5) = MAX( VMAX(7,5),XM(IAMICR+I-1+NE*4))
          VMAX(7,6) = MAX( VMAX(7,6),XM(IAMICR+I-1+NE*5))
          VMAX(7,7) = MAX( VMAX(7,7),XM(IAMICR+I-1+NE*6))
          VMAX(7,8) = MAX( VMAX(7,8),XM(IAMICR+I-1+NE*7))
 99     CONTINUE
C
      END IF
      END
