      SUBROUTINE CALREG(M,XM,DM,IADX,IADY,LEXY,NP1,IMPRES,IMPRIM,ILANG,
     +                     NBRCOU,IFLAGF,ITRFON)
CCC     +                  XMIZZ,XMAZZ,YMIZZ,YMAZZ,NBRCOU,ITRFON)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT:  CALCULER LES COEFICIENTS DE LA REGRESSION LINEAIRE 
C     ---   ( TRACOW)    
C           M,XM,DM : LE SUPER TABLEAU
C           IADX    : TABLEAU DES ADRESSES DANS DES VALEURS DE X
C           IADY    : TABLEAU DES ADRESSES DANS DES VALEURS DE Y
C           LEXY    : TABLEAU DES LONGUEURS POUR X ET Y
C           IMPRES  : IMPRESSION
C           IMPRIM  : UNITE LOGIQUE
C           ILANG   : LANGUE
C           NBRCOU  : NOMBRE DE COURBE 
C           IFLAGF  : POUR LE NOM DU TABLEAU
C           ITRFON  : 0 ON DONNE L'EQUATION ET ON TRACE L'INTERPOLE,
C                     1 ON DONNE L'EQUATION DE L'INTERPOLE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : S. NAILI - LMP -  JUIN 1989
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER          M(*),IADX(*),IADY(*),LEXY(*),NP1(*)
      REAL             XM(*)
      DOUBLE PRECISION DM(*)
      CHARACTER*(*)    IMPRES(11,*)
      CHARACTER*80     FONREL,FONREP
      CHARACTER*4      OUINON 
C      REAL             XMIZZ(10),XMAZZ(10),YMIZZ(10),YMAZZ(10)
C     **********  COMMONS 
C     ******   OBJET :
C      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
C     +                YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
C
 6000 FORMAT(1X,78('-'))
 6001 FORMAT(A)
 6004 FORMAT(A,1X,2(G15.7))
 6005 FORMAT(A,2X,I2)
 6006 FORMAT(A,A/1X,78('-'))
 6009 FORMAT(' -- CALCUL DES COEFFICIENTS DE L''INTERPOLATION --') 
 6010 FORMAT(' -- OK 0 OU NUMERO DE L''ITEM A MODIFIER ? ')
 6011 FORMAT(A,I2,A,A35,1X,A,/,1X,78('-'))
 6012 FORMAT(A,I2,A)
 6013 FORMAT(A,A)
 6014 FORMAT(A,I2,A,A35,1X,A)
 6015 FORMAT(A,2X,A,A35,1X,G15.7,/,1X,78('-'))
 6016 FORMAT(A32,A)
C
      REGL2  = 0.
      REGP2  = 0. 
      FONREL = ' '
      FONREP = ' '
C

 5000 CONTINUE 
      WRITE(IMPRIM,6009) 
      WRITE(IMPRIM,6000)
      IMPRES(1,1)  = ' REGRESSION AFFINE        | '
      IMPRES(2,1) =  ' DE COEFFICIENTS          | '
      IMPRES(1,2)  = ' AFFINE REGRESION         | '
      IMPRES(2,2) =  ' WITH RATIOS              | '
      WRITE(IMPRIM,6014) ' | ',10,' | ',IMPRES(1,ILANG+1),
     +                   FONREL
      WRITE(IMPRIM,6015) ' | ',' | ',IMPRES(2,ILANG+1),
     +                   REGL2 
      IMPRES(1,1)  = ' REGRESSION LINEAIRE      | '
      IMPRES(2,1) =  ' DE COEFFICIENT           | '
      IMPRES(1,2)  = ' LINEAR       REGRESION   | '
      IMPRES(2,2) =  ' WITH RATIO               | '
      WRITE(IMPRIM,6014) ' | ',15,' | ',IMPRES(1,ILANG+1),
     +                   FONREP
      WRITE(IMPRIM,6015) ' | ',' | ',IMPRES(2,ILANG+1),
     +                   REGP2 
      IMPRES(11,1)  = ' | 95 |  COURBE A AJOUTER         | '
      IMPRES(11,2)  = ' | 95 |  CURVE TO BE ADDED        | '
      IMPRES(2,1) = ' NON                                '
      IMPRES(2,2) = ' NO                                 '
      IMPRES(1,1) = ' OUI                                '
      IMPRES(1,2) = ' YES                                '
      WRITE (IMPRIM,6006) IMPRES(11,ILANG+1),IMPRES(ITRFON+1,ILANG+1)
C
C---------------------------------------------------------------------
C                          CALCUL A EFFECTUER OU OK
C--------------------------------------------------------------------- 
C
      WRITE(IMPRIM,6010)
      CALL LIBCAR(OUINON)
      IF( OUINON(1:1).EQ.'0' ) THEN 
        RETURN
      ENDIF 
C     --------------------------------------------------------
      IF( OUINON(1:2).EQ.'10' ) THEN
         IMPRES(1,1) = ' -- NUMERO DE LA COURBE OU DOIVENT '
         IMPRES(2,1) = '    ETRE CALCULES LES COEFICIENTS ? '
         IMPRES(1,2)  = ' '
         IMPRES(2,2) =  ' '
         WRITE(IMPRIM,6001) IMPRES(1,ILANG+1)
         WRITE(IMPRIM,6001) IMPRES(2,ILANG+1)
         CALL LIBENT( NUMCOU ) 
         IF( NUMCOU .GT. NBRCOU .OR. NUMCOU .LE. 0 ) THEN
            IMPRES(1,1) = ' %% ERREUR : LA COURBE NUMERO :  '
            IMPRES(2,1) = ' N''EXISTE PAS                   '
            IMPRES(1,2)  = ' '
            IMPRES(2,2) =  ' '
            WRITE(IMPRIM,6012) IMPRES(1,ILANG+1),NUMCOU,
     +                         IMPRES(2,ILANG+1)
            GOTO 5000
         ENDIF
         IAX  = IADX( NUMCOU )
         IAY  = IADY( NUMCOU )
         NP   = LEXY( NUMCOU )
         CALL REGLIN(XM(IAX),XM(IAY),NP,A,B,REGL2)
         IF ( NBRCOU .GE. 20 ) THEN
            IMPRES(1,1) = ' ** WARNING : LE NOMBRE MAXIMUM  '
            IMPRES(2,1) = ' DE COURBES EST ATTEINT, PAS D''AJOUT ' 
            IMPRES(1,2)  = ' '
            IMPRES(2,2) =  ' '
            WRITE(IMPRIM,6001) IMPRES(1,ILANG+1)
            WRITE(IMPRIM,6001) IMPRES(2,ILANG+1)
            GO TO 5000
         END IF 
         IF ( ITRFON .EQ. 0 ) THEN 
C            
             XDEB = XM(IAX)
             XFIN = XM(IAX+NP-1)
             LE     = 2
             IFLAGF = IFLAGF + 1 
             WRITE ( OUINON , '(A3,I1)' ) 'FAX',IFLAGF
             CALL READRE(2,OUINON,IAX,LE,M,NRET)
             WRITE ( OUINON , '(A3,I1)' ) 'FAY',IFLAGF
             CALL READRE(2,OUINON,IAY,LE,M,NRET)
             NBRCOU = NBRCOU + 1 
             IADX(NBRCOU) = IAX
             IADY(NBRCOU) = IAY
             LEXY(NBRCOU) = LE
             NP1(NBRCOU)  = 1 
C
             XM(IAX)   = XDEB
             XM(IAX+1) = XFIN  
             XM(IAY)   = XDEB * A + B
             XM(IAY+1) = XFIN * A + B
         END IF
         IF( REGL2.LT.0.9 ) THEN
            IMPRES(1,1) = ' ** WARNING : LE COEFFICIENT DE '
            IMPRES(2,1) = ' LA REGRESSION EST MAUVAIS '
            IMPRES(1,2)  = ' '
            IMPRES(2,2) =  ' '
            WRITE(IMPRIM,6016) IMPRES(1,ILANG+1),IMPRES(2,ILANG+1)
         ENDIF   
         WRITE(FONREL,'(A3,E16.6,A5,E16.6)') 'Y =',A,'* X +',B
         GOTO 5000
C     --------------------------------------------------------
      ELSE IF( OUINON(1:2).EQ.'15' ) THEN
         IMPRES(1,1) = ' -- NUMERO DE LA COURBE OU DOIT    '
         IMPRES(2,1) = '    ETRE CALCULE  LE COEFFICIENT ? '
         IMPRES(1,2)  = ' '
         IMPRES(2,2) =  ' '
         WRITE(IMPRIM,6001) IMPRES(1,ILANG+1)
         WRITE(IMPRIM,6001) IMPRES(2,ILANG+1)
         CALL LIBENT( NUMCOU )
         IF( NUMCOU .GT. NBRCOU .OR. NUMCOU .LE. 0 ) THEN
            IMPRES(1,1) = ' %% ERREUR : LA COURBE NUMERO :  '
            IMPRES(2,1) = ' N''EXISTE PAS                   '
            IMPRES(1,2)  = ' '
            IMPRES(2,2) =  ' '
            WRITE(IMPRIM,6012) IMPRES(1,ILANG+1),NUMCOU,
     +                         IMPRES(2,ILANG+1)
            GOTO 5000
         ENDIF
         IAX  = IADX( NUMCOU )
         IAY  = IADY( NUMCOU )
         NP   = LEXY( NUMCOU )
         CALL REGPRO(XM(IAX),XM(IAY),NP,A,REGP2)
         IF ( NBRCOU .GE. 20 ) THEN
            IMPRES(1,1) = ' ** WARNING : LE NOMBRE MAXIMUM  '
            IMPRES(2,1) = ' DE COURBES EST ATTEINT, PAS D''AJOUT ' 
            IMPRES(1,2)  = ' '
            IMPRES(2,2) =  ' '
            WRITE(IMPRIM,6001) IMPRES(1,ILANG+1)
            WRITE(IMPRIM,6001) IMPRES(2,ILANG+1)
            GO TO 5000
         END IF 
         IF ( ITRFON .EQ. 0 ) THEN 
             XDEB = XM(IAX)
             XFIN = XM(IAX+NP-1)
             LE     = 2
             IFLAGF = IFLAGF + 1 
             WRITE ( OUINON , '(A3,I1)' ) 'FLX',IFLAGF
             CALL READRE(2,OUINON,IAX,LE,M,NRET)
             WRITE ( OUINON , '(A3,I1)' ) 'FLY',IFLAGF
             CALL READRE(2,OUINON,IAY,LE,M,NRET)
             NBRCOU = NBRCOU + 1 
             IADX(NBRCOU) = IAX
             IADY(NBRCOU) = IAY
             LEXY(NBRCOU) = LE
             NP1(NBRCOU)  = 1 
C                                             
             XM(IAX)   = 0.
             XM(IAX+1) = XFIN  
             XM(IAY)   = 0.
             XM(IAY+1) = XFIN * A 
         END IF
         IF( REGP2.LT.0.9 ) THEN
            IMPRES(1,1) = ' ** WARNING : LE COEFFICIENT DE '
            IMPRES(2,1) = ' LA REGRESSION EST MAUVAIS '
            IMPRES(1,2)  = ' '
            IMPRES(2,2) =  ' '
            WRITE(IMPRIM,6016) IMPRES(1,ILANG+1),IMPRES(2,ILANG+1)
         ENDIF   
         WRITE(FONREP,'(A3,E16.6,A3)') 'Y =',A,'* X'
         GOTO 5000
      ELSE IF( OUINON(1:2).EQ.'95' ) THEN 
          IF ( ITRFON .EQ. 0 ) THEN
             ITRFON = 1 
          ELSE
             ITRFON = 0
          END IF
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




