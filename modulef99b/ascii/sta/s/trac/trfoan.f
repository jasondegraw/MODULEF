      SUBROUTINE TRFOAN(M,XM,DM,IADX,IADY,LEXY,NP1,IMPRES,IMPRIM,ILANG,
     +           XMIZZ,XMAZZ,YMIZZ,YMAZZ,NBRCOU,IFLAGF,INIFON,LIGNE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT:  DEFINIR LA FONCTION A TRACER ( TRACOW)    
C     ---   
C           M,XM,DM : LE SUPER TABLEAU
C           IADX    : TABLEAU DES ADRESSES DES VALEURS DE X
C           IADY    : TABLEAU DES ADRESSES DES VALEURS DE Y
C           LEXY    : TABLEAU DES LONGUEURS POUR X ET Y
C           NP1     : TABLEAU DU DEBUT DES VALEURS
C           IMPRES  : IMPRESSION
C           IMPRIM  : UNITE LOGIQUE
C           ILANG   : LANGUE
C           NBRCOU  : NOMBRE DE COURBE
C           IFLAGF  : NOMBRE DE FONCTION  POUR LE NOM DU TABLEAU)
C           INIFON  : INITIALISATION PAR FONCTION ANALYTIQUE ( INIFON=1
C                     SI INIFON=0 )
C           FICNOP  : RECUPERER LA DERNIERE FONCTION TRACER
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : S. NAILI - LMP -  JUIN 1989
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER          M(*),IADX(*),IADY(*),LEXY(*),NP1(*)
      REAL             XMIZZ(10),XMAZZ(10),YMIZZ(10),YMAZZ(10)
      REAL             XM(*)
      DOUBLE PRECISION DM(*)
      CHARACTER*(*)    IMPRES(11,*),LIGNE(*)
      CHARACTER*4      OUINON 
      CHARACTER*72     FONC(6),FICNOP
C     **********  COMMONS 
C     ******   OBJET :
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
C     ******   ZOOMS :
CCCCCC      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
C
 6000 FORMAT(1X,78('-'))
 6001 FORMAT(A)
 6004 FORMAT(A,1X,2(G15.7))
 6005 FORMAT(A,2X,I2)
 6009 FORMAT(' -- TRACE D''UNE FONCTION DONNEE AU CLAVIER -- ') 
 6010 FORMAT(' -- OK 0 OU NUMERO DE L ''ITEM A MODIFIER ? ')
 6011 FORMAT(A,I2,A,A35,1X,A,/,1X,78('-'))
 6012 FORMAT(A,I2,A,A35,1X,A)
 6013 FORMAT(A,2X,A,A35,1X,A,/,1X,78('-'))
 6014 FORMAT(A,I2,A,A35,1X,I4,/,1X,78('-'))
C
      LE  = 100  
      DO 7 I = 1,6
         FONC(I) = ' '
7     CONTINUE
C
 5000 CONTINUE
      WRITE(IMPRIM,6009) 
      IF( INIFON .NE. 1 ) THEN
         IMPRES(1,1) = ' ** EXTREMA DES COURBES EN X  :'
         IMPRES(1,2) = ' ** CURVES''S EXTREMA IN X   :  '
         IMPRES(2,1) = ' ** EXTREMA DES COURBES EN Y  :'
         IMPRES(2,2) = ' ** CURVES''S EXTREMA IN Y   :  ' 
         IMPRES(3,1) = ' ** NOMBRE DE COURBES TRACEES :'
         IMPRES(3,2) = ' ** NUMBER OF CURVES : ' 
         WRITE (IMPRIM,6004) IMPRES(1,ILANG+1),
     +                       XMIZZ(NUMBER),XMAZZ(NUMBER)
         WRITE (IMPRIM,6004) IMPRES(2,ILANG+1),
     +                       YMIZZ(NUMBER),YMAZZ(NUMBER)
         WRITE (IMPRIM,6005) IMPRES(3,ILANG+1),NBRCOU
      ENDIF
C     
      WRITE(IMPRIM,6000)
      IMPRES(1,1)  = ' COURBE DEFINIE PAR Y = F(X)      | '
      IMPRES(1,2) =  ' CURVE DEFINE BY Y = F(X)         | ' 
      LONG  = MIN( LEN(FONC(1)) + 6 , 72 )
      WRITE(IMPRIM,6011) ' | ',10,' | ',IMPRES(1,ILANG+1),
     +                   FONC(1)(1:LONG) 
      IMPRES(1,1)  = ' COURBE DEFINIE PAR X = F(Y)      | '
      IMPRES(1,2) =  ' CURVE DEFINE BY X = F(Y)         | '
      LONG  = MIN( LEN(FONC(2)) + 6 , 72 )
      WRITE(IMPRIM,6011) ' | ',20,' | ',IMPRES(1,ILANG+1), 
     +                   FONC(2)(1:LONG) 
      IMPRES(1,1)  = ' COURBE PARAMETREE DEFINIE PAR :  | '
      IMPRES(2,1) =  '    X = F(T) ET Y = G(T)          | '
      IMPRES(1,2)  = ' PARAMETER CURVE DEFINE BY :      | '
      IMPRES(2,2) =  '    X = F(T) ET Y = G(T)          | '
      LONG1  = MIN( LEN(FONC(3)) + 6 , 72 ) 
      LONG2  = MIN( LEN(FONC(4)) + 6 , 72 ) 
      WRITE(IMPRIM,6012) ' | ',30,' | ',IMPRES(1,ILANG+1),
     +                   FONC(3)(1:LONG1) 
      WRITE(IMPRIM,6013) ' | ',' | ',IMPRES(2,ILANG+1),
     +                   FONC(4)(1:LONG2) 
      IMPRES(1,1)  = ' NOMBRE DE POINTS                 | '
      IMPRES(1,2) =  ' NUMBER OF DOTS                   | ' 
      WRITE(IMPRIM,6014) ' | ',40,' | ',IMPRES(1,ILANG+1),LE
C
C---------------------------------------------------------------------
C                          MODIFICATION DE L'ETAT OU OK
C---------------------------------------------------------------------
C     
      IF( NBRCOU.GT.20 ) THEN
         IMPRES(1,1) = ' =-= VOUS AVEZ DEPASSES LE NOMBRE DE'
         IMPRES(2,1) = ' =-=      COURBES AUTORISES ....    '
         IMPRES(3,1) = ' =-= RETOUR AU MENU GENERAL ........'
         IMPRES(4,1) = ' =-=      TAPEZ UN CARACTERE ....   ' 
         WRITE(IMPRIM,6001) IMPRES(1,ILANG+1)
         WRITE(IMPRIM,6001) IMPRES(2,ILANG+1)
         WRITE(IMPRIM,6001) IMPRES(3,ILANG+1)
         WRITE(IMPRIM,6001) IMPRES(4,ILANG+1)
         CALL LIBCAR( OUINON )
         RETURN
      ELSE   
         WRITE(IMPRIM,6010)
      ENDIF
      CALL LIBCAR(OUINON)
      IF( OUINON(1:1).EQ.'0' ) THEN 
        RETURN
      ENDIF
      IF (OUINON(1:2).EQ.'10') THEN
        IMPRES(1,1) = ' EXTREMA EN X A UTILISER          ? '
        IMPRES(1,2) = ' X''S EXTREMA TO BE CONSIDER       ? '
        WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
        CALL LIBRSP( XMIN )
        CALL LIBRSP( XMAX )
        IMPRES(1,1) =  ' --  DONNER L''EXPRESSION F(X) --   '
        IMPRES(2,1) =  '  EN FINISSANT PAR ;                '
        IMPRES(3,1) =  ' --  EXEMPLE : F(X) = X**2 + COS(X);'
        IMPRES(4,1) =  '          OU : F(X) = X*X + COS(X) ;'
        WRITE(IMPRIM,6001) IMPRES(1,ILANG+1)
        WRITE(IMPRIM,6001) IMPRES(2,ILANG+1)
        WRITE(IMPRIM,6001) IMPRES(3,ILANG+1)
        WRITE(IMPRIM,6001) IMPRES(4,ILANG+1)
C 
        IFLAGF = IFLAGF + 1
        NBRCOU = NBRCOU + 1 
        J = NBRCOU
        IAX = 0
        IAY = 0
        CALL FONINI(M,10000,ICODE)
        CALL FONDES(M,IFON,ICODE)
        WRITE ( OUINON , '(A3,I1)' ) 'FCX',IFLAGF
        CALL READRE(2,OUINON,IAX,LE,M,NRET)
        WRITE ( OUINON , '(A3,I1)' ) 'FCY',IFLAGF
        CALL READRE(2,OUINON,IAY,LE,M,NRET)
        IADX(J) = IAX
        IADY(J) = IAY
        LEXY(J) = LE 
        NP1(J) = 1 
        DXX = ABS( XMAX - XMIN ) / (LE-1) 
        XX  = XMIN
        DO 1 I = 1,LE
           CALL FON1RR(M,IFON,XX,YY,ICODE)
           XM(IAX+I-1) = XX
           XM(IAY+I-1) = YY 
           XX = XX + DXX
1       CONTINUE
        CALL MINMAX(LE,XM(IADX(J)),1,1,1,1,VALMIX,VALMAX)
        CALL MINMAX(LE,XM(IADY(J)),1,1,1,1,VALMIY,VALMAY)
        IF( INIFON .EQ. 1 ) THEN
           XMIO(NUMBER) = VALMIX
           XMAO(NUMBER) = VALMAX
           YMIO(NUMBER) = VALMIY
           YMAO(NUMBER) = VALMAY
        ELSE
           XMIO(NUMBER) = MIN( VALMIX,XMIO(NUMBER) )
           XMAO(NUMBER) = MAX( VALMAX,XMAO(NUMBER) )
           YMIO(NUMBER) = MIN( VALMIY,YMIO(NUMBER) )
           YMAO(NUMBER) = MAX( VALMAY,YMAO(NUMBER) )
        END IF
C        XMIZ(6) = XMIO(NUMBER)
C        XMAZ(6) = XMAO(NUMBER)
C        YMIZ(6) = YMIO(NUMBER)
C        YMAZ(6) = YMAO(NUMBER)
        XMIZZ(NUMBER) = XMIO(NUMBER)
        XMAZZ(NUMBER) = XMAO(NUMBER)
        YMIZZ(NUMBER) = YMIO(NUMBER)
        YMAZZ(NUMBER) = YMAO(NUMBER)
        CALL FONDRL(FICNOP)
        FONC(1) = FICNOP
        GOTO 5000
      ELSE IF (OUINON(1:2).EQ.'20') THEN 
        IMPRES(1,1) = ' EXTREMA EN Y A UTILISER          ? '
        IMPRES(1,2) = ' Y''S EXTREMA TO BE CONSIDER       ? '
        WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
        CALL LIBRSP( YMIN )
        CALL LIBRSP( YMAX )
        IMPRES(1,1) =  ' --  DONNER L''EXPRESSION F(Y) --   '
        IMPRES(2,1) =  '  EN FINISSANT PAR ;                '
        IMPRES(3,1) =  ' --  EXEMPLE : F(Y) = Y**2 + COS(Y);'
        IMPRES(4,1) =  '          OU : F(Y) = Y*Y + COS(Y) ;'
        WRITE(IMPRIM,6001) IMPRES(1,ILANG+1)
        WRITE(IMPRIM,6001) IMPRES(2,ILANG+1)
        WRITE(IMPRIM,6001) IMPRES(3,ILANG+1)
        WRITE(IMPRIM,6001) IMPRES(4,ILANG+1)
C 
        IFLAGF = IFLAGF + 1
        NBRCOU = NBRCOU + 1 
        J = NBRCOU
        IAX = 0
        IAY = 0
        CALL FONINI(M,10000,ICODE)
        CALL FONDES(M,IFON,ICODE)
        WRITE ( OUINON , '(A3,I1)' ) 'FKX',IFLAGF
        CALL READRE(2,OUINON,IAX,LE,M,NRET)
        WRITE ( OUINON , '(A3,I1)' ) 'FKY',IFLAGF
        CALL READRE(2,OUINON,IAY,LE,M,NRET)
        IADX(J) = IAX
        IADY(J) = IAY
        LEXY(J) = LE 
        NP1(J) = 1 
        DYY = ABS( YMAX - YMIN ) / (LE-1) 
        YY  = YMIN
        DO 2 I = 1,LE
           CALL FON1RR(M,IFON,YY,XX,ICODE)
           XM(IAX+I-1) = XX
           XM(IAY+I-1) = YY 
           YY = YY + DYY
2       CONTINUE
        CALL MINMAX(LE,XM(IADX(J)),1,1,1,1,VALMIX,VALMAX)
        CALL MINMAX(LE,XM(IADY(J)),1,1,1,1,VALMIY,VALMAY)
        IF( INIFON .EQ. 1 ) THEN
           XMIO(NUMBER) = VALMIX
           XMAO(NUMBER) = VALMAX
           YMIO(NUMBER) = VALMIY
           YMAO(NUMBER) = VALMAY
        ELSE
           XMIO(NUMBER) = MIN( VALMIX,XMIO(NUMBER) )
           XMAO(NUMBER) = MAX( VALMAX,XMAO(NUMBER) )
           YMIO(NUMBER) = MIN( VALMIY,YMIO(NUMBER) )
           YMAO(NUMBER) = MAX( VALMAY,YMAO(NUMBER) )
        END IF
C        XMIZ(6) = XMIO(NUMBER)
C        XMAZ(6) = XMAO(NUMBER)
C        YMIZ(6) = YMIO(NUMBER)
C        YMAZ(6) = YMAO(NUMBER)
        XMIZZ(NUMBER) = XMIO(NUMBER)
        XMAZZ(NUMBER) = XMAO(NUMBER)
        YMIZZ(NUMBER) = YMIO(NUMBER)
        YMAZZ(NUMBER) = YMAO(NUMBER)
        CALL FONDRL(FICNOP) 
        FONC(2) = FICNOP
        GOTO 5000
      ELSE IF (OUINON(1:2).EQ.'30') THEN
        IMPRES(1,1) = ' EXTREMA EN T A UTILISER          ? '
        IMPRES(1,2) = ' T''S EXTREMA TO BE CONSIDER       ? '
        WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
        CALL LIBRSP( TMIN )
        CALL LIBRSP( TMAX )
C
        IMPRES(1,1) =  ' --  DONNER L''EXPRESSION F(T) --   '
        IMPRES(2,1) =  '  EN FINISSANT PAR ; ( X = F(T) )   '
        IMPRES(3,1) =  ' --  EXEMPLE : F(T) = T**2 + COS(T);'
        IMPRES(4,1) =  '          OU : F(T) = T*T + COS(T) ;'
        WRITE(IMPRIM,6001) IMPRES(1,ILANG+1)
        WRITE(IMPRIM,6001) IMPRES(2,ILANG+1)
        WRITE(IMPRIM,6001) IMPRES(3,ILANG+1)
        WRITE(IMPRIM,6001) IMPRES(4,ILANG+1)
C 
        NBRCOU = NBRCOU + 1 
        IFLAGF = IFLAGF + 1
        J = NBRCOU
        LEXY(J) = LE 
        NP1(J) = 1 
        J = NBRCOU
        IAX = 0
        CALL FONINI(M,10000,ICODE)
        CALL FONDES(M,IFON,ICODE)
        WRITE ( OUINON , '(A3,I1)' ) 'FTX',IFLAGF
        CALL READRE(2,OUINON,IAX,LE,M,NRET)
        IADX(J) = IAX
        DTT = ABS( TMAX - TMIN ) / (LE-1) 
        TT  = TMIN
        DO 5 I = 1,LE
           CALL FON1RR(M,IFON,TT,XX,ICODE)
           XM(IAX+I-1) = XX
           TT = TT + DTT
5       CONTINUE
        CALL FONDRL(FICNOP)
        FONC(3) = FICNOP
C
        IMPRES(1,1) =  ' --  DONNER L''EXPRESSION G(T) --   '
        IMPRES(2,1) =  '  EN FINISSANT PAR ; ( Y = G(T) )   '
        IMPRES(3,1) =  ' --  EXEMPLE : G(T) = T**2 + COS(T);'
        IMPRES(4,1) =  '          OU : G(T) = T*T + COS(T) ;'
        WRITE(IMPRIM,6001) IMPRES(1,ILANG+1)
        WRITE(IMPRIM,6001) IMPRES(2,ILANG+1)
        WRITE(IMPRIM,6001) IMPRES(3,ILANG+1)
        WRITE(IMPRIM,6001) IMPRES(4,ILANG+1)
C
        IAY = 0
        CALL FONINI(M,10000,ICODE)
        CALL FONDES(M,IFON,ICODE)
        WRITE ( OUINON , '(A3,I1)' ) 'FTY',IFLAGF
        CALL READRE(2,OUINON,IAY,LE,M,NRET)
        IADY(J) = IAY
        TT  = TMIN
        DO 6 I = 1,LE
           CALL FON1RR(M,IFON,TT,YY,ICODE)
           XM(IAY+I-1) = YY
           TT = TT + DTT
6       CONTINUE
        CALL MINMAX(LE,XM(IADX(J)),1,1,1,1,VALMIX,VALMAX)
        CALL MINMAX(LE,XM(IADY(J)),1,1,1,1,VALMIY,VALMAY)
        IF( INIFON .EQ. 1 ) THEN
           XMIO(NUMBER) = VALMIX
           XMAO(NUMBER) = VALMAX
           YMIO(NUMBER) = VALMIY
           YMAO(NUMBER) = VALMAY
        ELSE
           XMIO(NUMBER) = MIN( VALMIX,XMIO(NUMBER) )
           XMAO(NUMBER) = MAX( VALMAX,XMAO(NUMBER) )
           YMIO(NUMBER) = MIN( VALMIY,YMIO(NUMBER) )
           YMAO(NUMBER) = MAX( VALMAY,YMAO(NUMBER) )
        END IF
C        XMIZ(6) = XMIO(NUMBER)
C        XMAZ(6) = XMAO(NUMBER)
C        YMIZ(6) = YMIO(NUMBER)
C        YMAZ(6) = YMAO(NUMBER)
        XMIZZ(NUMBER) = XMIO(NUMBER)
        XMAZZ(NUMBER) = XMAO(NUMBER)
        YMIZZ(NUMBER) = YMIO(NUMBER)
        YMAZZ(NUMBER) = YMAO(NUMBER)
        CALL FONDRL(FICNOP)
        FONC(4) = FICNOP
        GOTO 5000
      ELSE IF (OUINON(1:2).EQ.'40') THEN
        IMPRES(1,1) = ' NOMBRE DE POINTS                 ? '
        IMPRES(1,2) = ' NUMBER OF DOTS                   ? '
        WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
        CALL LIBENT( LE )
        GOTO 5000
      ELSE
C        ---  MAUVAIS CHOIX 
          IMPRES(1,1) = ' ERREUR DE CHOIX : RETAPER LE NUMERO '         
          IMPRES(1,2) = ' ERROR IN CHOICE:ENTER AGAIN A NUMBER'
          WRITE (IMPRIM,6001) IMPRES(1,ILANG+1)
          GOTO 5000
      END IF
C
      END
