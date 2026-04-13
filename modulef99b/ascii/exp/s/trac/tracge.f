      SUBROUTINE TRACGE(M,NUMERO,IOPTRA,VX,VY,NP1,NP2,NUMCOU,NBRCOU,
     +                  INTERV)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DU TRACE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  NUMERO : NUMERO ASSOCIE A LA COURBE ( 1 A 10 ) A TRACER 
C  NUMCOU : NUMERO DE LA COURBE A TRACER  
C  IOPTRA(1) : 0 : TRAITS, 1 : SYMBOLES, 2 : TRAITS REMPLISSAGE
C              3 : HISTO , 4 : HISTO REMPLISSAGE
C             -1 : TRAITS ET SYMBOLES
C  INTERV : SI > 0 TOUS LES INTERV INTERVALLES ON LEVE LA PLUME ET 
C           ON PASSE AU POINT SUIVANT
C  INTERV : SI < 0 ON PREND UN POINT TOUT LES |INTERV| POINTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE      INRIA 1986
C  ...................................................................
      DIMENSION M(*),VX(*),VY(*),XX(2),YY(2)
      REAL XMA(4),P1(4),P2(4),CX(4),CY(4),DECAL
      LOGICAL FREJET,FCLIP2
      INTEGER PILE,COUL,TRAIT,TYPE,SYMB,TAIL
      DIMENSION IOPTRA(8)
      INTEGER COULRF
      EXTERNAL COULRF
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRZ /IEZOOM,XMIZ(10),XMAZ(10),YMIZ(10),YMAZ(10)
      COMMON/ TRGRAX /IDEFGR,IMODX,ITRACX,NBINTX,NBSUBX,XLONG,IFORMX,
     +                TAIXX,TAIXY,IQUAD
      COMMON/ TRGRAY /IMODY,ITRACY,NBINTY,NBSUBY,YLONG,IFORMY,
     +                TAIYX,TAIYY
      COMMON /TRCARA /ICOUL(20),ITRAIT(20),ITYPE(20),ISYMB(20),
     +                ITAIL(20),IEPAI(20)
C     ------------------------------------------------------------------
C     ------   DEFINITION DE LA FENETRE POUR LE DESSIN DE L'OBJET   ----
C     ------------------------------------------------------------------
      IFEN = 5   
      IF ( IELEG .EQ. 1 ) IFEN = 1
      IF ( NUMCOU .EQ. 1 ) THEN
         X1 = XMIF(IFEN)
         X2 = XMAF(IFEN)
         Y1 = YMIF(IFEN)
         Y2 = YMAF(IFEN)
         CALL FENTR2(X1,X2,Y1,Y2)
         CALL FENTRI(X1,X2,Y1,Y2)
         CALL THICK(0.01)
C     ------------------------------------------------------------------
C     ------   DEFINITION DU MASQUE                      ---------------
C     ------------------------------------------------------------------
         IMA = PILE(NUMERO)
         X1 = XMIM(NUMERO,IMA)
         X2 = XMAM(NUMERO,IMA)
         Y1 = YMIM(NUMERO,IMA)
         Y2 = YMAM(NUMERO,IMA)
         CALL MASQU2(X1,X2,Y1,Y2)
         CALL MASQUI(X1,X2,Y1,Y2)
      END IF
C
      IELEGS = IELEG
      IF ( IEZOOM .EQ. 2  .OR.  IEZOOM .EQ. 4 ) THEN
         IELEG = 0
      END IF
C     ------------------------------------------------------------------
C     -----------   LES DIFFERENTS TYPES DE TRACES           -----------
C     ------------------------------------------------------------------
C     ------   TRACE DE LA COURBE                       ------
      EPAIS = FLOAT(IOPTRA(2))/10.
C     ---  AXES PASSANT PAR O   ---
      EPAIS0 = 1.5 * EPAIS 
      CALL THICK(EPAIS0)
      CALL DRAW3(2)
      IMA = PILE(NUMERO)
      IF ( XMIZ(IMA) * XMAZ(IMA) .LE. 0 ) THEN
         XX(1) = 0.
         XX(2) = 0.
         YY(1) = YMIZ(IMA)
         YY(2) = YMAZ(IMA)
         IF ( IOPTRA(5) .EQ. 2 ) THEN
            YY(1) = LOG10(YY(1))
            YY(2) = LOG10(YY(2))
         END IF
         CALL POLY2(XX,YY,2)
      END IF
      IF ( YMIZ(IMA) * YMAZ(IMA) .LE. 0 ) THEN
         XX(1) = XMIZ(IMA)
         XX(2) = XMAZ(IMA)
         IF ( IOPTRA(5) .EQ. 1 ) THEN
            XX(1) = LOG10(XX(1))
            XX(2) = LOG10(XX(2))
         END IF
         YY(1) = 0.
         YY(2) = 0.
         CALL POLY2(XX,YY,2)
      END IF 
      IF ( IQUAD .EQ. 1 .OR. IQUAD .EQ. 2 ) THEN
C     ------   QUADRILLAGE   ------ 
         EPAIS0 = EPAIS 
         EPAIS1 = 0.5 * EPAIS
         CALL THICK(EPAIS0)
         XIZ = XMIZ(IMA)
         XAZ = XMAZ(IMA)
         YIZ = YMIZ(IMA)
         YAZ = YMAZ(IMA) 
         IF ( IOPTRA(5) .EQ. 1 ) THEN
            XIZ = LOG10(XMIZ(IMA))
            XAZ = LOG10(XMAZ(IMA))
         ELSE IF ( IOPTRA(5) .EQ. 2 ) THEN
            YIZ = LOG10(YMIZ(IMA))
            YAZ = LOG10(YMAZ(IMA))
         ELSE IF ( IOPTRA(5) .EQ. 3 ) THEN
            XIZ = LOG10(XMIZ(IMA))
            XAZ = LOG10(XMAZ(IMA))
            YIZ = LOG10(YMIZ(IMA))
            YAZ = LOG10(YMAZ(IMA))
         END IF
         XSIZ = XIZ
         DO 10 I=1,NBINTX
            CALL THICK(EPAIS0)
            XX(1) = XIZ  + FLOAT(I) * ( XAZ - XIZ ) / FLOAT(NBINTX)
            YY(1) = YIZ
            XX(2) = XX(1)
            YY(2) = YAZ
            IF ( I .LT. NBINTX ) CALL POLY2(XX,YY,2) 
            XSAZ  = XX(1) 
            XSAUV = XX(1)
            IF ( IQUAD .EQ. 2 ) THEN
               CALL THICK(EPAIS1)
               DO 11 J=1,NBSUBX - 1
                  XX(1) = XSIZ  + FLOAT(J) * ( XSAZ - XSIZ )
     +                                           / FLOAT(NBSUBX)
                  YY(1) = YIZ
                  XX(2) = XX(1)
                  YY(2) = YAZ
                  CALL POLY2(XX,YY,2) 
   11          CONTINUE
            END IF 
            XSIZ = XSAUV
   10    CONTINUE 
         YSIZ = YIZ
         DO 20 I=1,NBINTY
            CALL THICK(EPAIS0)
            YY(1) = YIZ  + FLOAT(I) * ( YAZ - YIZ ) / FLOAT(NBINTY)
            XX(1) = XIZ
            YY(2) = YY(1)
            XX(2) = XAZ 
            IF ( I .LT. NBINTY ) CALL POLY2(XX,YY,2)
            YSAZ  = YY(1)
            YSAUV =  YY(1)
            IF ( IQUAD .EQ. 2 ) THEN
               CALL THICK(EPAIS1)
               DO 12 J=1,NBSUBY - 1
                  YY(1) = YSIZ  + FLOAT(J) * ( YSAZ - YSIZ )
     +                                           / FLOAT(NBSUBY)
                  XX(1) = XIZ
                  YY(2) = YY(1)
                  XX(2) = XAZ 
                  CALL POLY2(XX,YY,2) 
   12          CONTINUE
            END IF  
            YSIZ = YSAUV
   20    CONTINUE
      END IF
C     -----------------------------------------------------------
C     ---   CARACTERISTIQUES DE LA COURBE DE NUMERO NUMCOU    ---
C     ----------------------------------------------------------- 
      COUL  = ICOUL(NUMCOU)
      TRAIT = ITRAIT(NUMCOU)
      TYPE  = ITYPE(NUMCOU)
      SYMB  = ISYMB(NUMCOU)
      TAIL  = ITAIL(NUMCOU)
      EPAIS =  0.25 * FLOAT( IEPAI(NUMCOU) ) 
C
      CALL THICK(EPAIS)
C
      IF   ( TYPE .EQ. -1  .OR. TYPE .EQ. 0 .OR. TYPE .EQ. 2 
     +  .OR. TYPE .EQ.  3  .OR. TYPE .EQ. 4               ) THEN 
C        ---   TYPE = 0, -1, 2, 3, 4
C        ---   TRACE AUX TRAITS   ---   
         CALL DRAW3(TRAIT)
         CALL LIGH3(-1,-1,COULRF(COUL))
         XMA(1) = XMIZ(IMA)
         XMA(2) = XMAZ(IMA)
         XMA(3) = YMIZ(IMA)
         XMA(4) = YMAZ(IMA)
         JINTER = 0
         XPREC  = VX(NP1)
         YPREC  = VY(NP1) 
C        ---   POUR LES HISTO  ---
         XDEB = XMA(1) 
         XFIN = XMA(2)
         IF ( IOPTRA(5) .EQ. 1 ) THEN
            XDEB = LOG10(XMIZ(IMA))
            XFIN = LOG10(XMAZ(IMA))
         ELSE IF ( IOPTRA(5) .EQ. 3 ) THEN
            XDEB = LOG10(XMIZ(IMA))
            XFIN = LOG10(XMAZ(IMA))
         END IF 
C
         DO 1 I=NP1,NP2-1
            IF (INTERV.GT.0) THEN
               IF (JINTER .EQ. INTERV) THEN
C         POSSIBILITES DE LEVER LA PLUME TOUS LES
C         INTERV INTERVALLES
C         DANS SE CAS ON PASSE AU POINT SUIVANT
                  JINTER = 0
                  GOTO 1
               ENDIF
              XX(1) = VX(I)
              YY(1) = VY(I)
            ELSEIF(INTERV.LT.0)THEN
               IF(I.EQ.NP2-1.OR.MOD(I,ABS(INTERV)).EQ.0)THEN
                 XX(1) = XPREC
                 YY(1) = YPREC
                 XPREC=VX(I+1)
                 YPREC=VY(I+1)
               ELSE
                 GOTO 1
               ENDIF
            ELSE
              XX(1) = VX(I)
              YY(1) = VY(I)
            ENDIF
            XX(2) = VX(I+1)
            YY(2) = VY(I+1)
C           ------   ECHELLE LINEAIRE OU LOG10   ---
            IF ( IOPTRA(5) .EQ. 1 ) THEN
               XX(1) = LOG10(XX(1))
               XX(2) = LOG10(XX(2))  
               XMA(1) = LOG10(XMIZ(IMA))
               XMA(2) = LOG10(XMAZ(IMA))
            ELSE IF ( IOPTRA(5) .EQ. 2 ) THEN
               YY(1) = LOG10(YY(1))
               YY(2) = LOG10(YY(2))
               XMA(3) = LOG10(YMIZ(IMA))
               XMA(4) = LOG10(YMAZ(IMA))
            ELSE IF ( IOPTRA(5) .EQ. 3 ) THEN
               XX(1) = LOG10(XX(1))
               XX(2) = LOG10(XX(2))
               YY(1) = LOG10(YY(1))
               YY(2) = LOG10(YY(2))
               XMA(1) = LOG10(XMIZ(IMA))
               XMA(2) = LOG10(XMAZ(IMA))
               XMA(3) = LOG10(YMIZ(IMA))
               XMA(4) = LOG10(YMAZ(IMA))
            END IF
C           ---   CLIP   ---
            P1(1) = XX(1)
            P1(2) = YY(1)
            P2(1) = XX(2)
            P2(2) = YY(2)
            CALL SCSO2D(P1,P2,XMA,FREJET,FCLIP2)
            IF ( FREJET ) GO TO 1 
            XX(1) = P1(1)
            YY(1) = P1(2)
            XX(2) = P2(1)
            YY(2) = P2(2)
            IF ( TYPE .EQ. 3 ) THEN 
C               ------   HISTOGRAMME :
                DIFX  = ( XX(2) - XX(1) ) / 2.
                CX(1) = MAX(XDEB,XX(1)-DIFX) 
                CX(1) = MIN(CX(1),XFIN) 
                CY(1) = XMA(3)
                CX(2) = CX(1)
                CY(2) = YY(1)  
                CALL POLY2(CX,CY,2) 
                CX(3) = MIN(XX(1)+DIFX,XMA(2))
                CY(3) = YY(1)
                CALL POLY2(CX(2),CY(2),2) 
                CX(4) = CX(3)
                CY(4) = XMA(3)
                CALL POLY2(CX(3),CY(3),2) 
C                
                XDEB  = CX(4) 
                IF ( I .EQ. NP2 - 1 ) THEN
                   DIFX  = ( XX(2) - XX(1) ) / 2.
                   CX(1) = MAX(XDEB,XX(2)-DIFX)  
                   CY(1) = XMA(3)
                   CX(2) = CX(1)
                   CY(2) = YY(2)  
                   CALL POLY2(CX,CY,2) 
                   CX(3) = MIN(XX(2)+DIFX,XMA(2))
                   CY(3) = YY(2)
                   CALL POLY2(CX(2),CY(2),2) 
                   CX(4) = CX(3)
                   CY(4) = XMA(3)
                   CALL POLY2(CX(3),CY(3),2) 
                END IF
                XFIN  = CX(4)
            ELSE  IF ( TYPE .EQ. 4  .AND. NBRCOU .EQ. 1 ) THEN
C               ------   HISTOGRAMME REMPLISSAGE :
                DIFX  = ( XX(2) - XX(1) ) / 2. 
                DECAL = DIFX / 10.
                CX(1) = MAX(XDEB,XX(1)-DIFX) 
                CX(1) = MIN(CX(1),XFIN) 
                CY(1) = XMA(3)
                CX(2) = CX(1)
                CY(2) = YY(1)  
                CX(3) = MIN(XX(1)+DIFX,XMA(2))
                CY(3) = YY(1)
                CX(4) = CX(3)
                CY(4) = XMA(3) 
                CX(1) = CX(1) +  DECAL
                CX(2) = CX(2) +  DECAL
                CX(3) = CX(3) -  DECAL
                CX(4) = CX(4) -  DECAL
                CALL POLY2F(CX,CY,4,COULRF(COUL), COULRF(COUL),0) 
C                
                XDEB  = CX(4) + DECAL
                IF ( I .EQ. NP2 - 1 ) THEN
                   DIFX  = ( XX(2) - XX(1) ) / 2.
                   CX(1) = MAX(XDEB,XX(2)-DIFX)  
                   CY(1) = XMA(3)
                   CX(2) = CX(1)
                   CY(2) = YY(2)  
                   CX(3) = MIN(XX(2)+DIFX,XMA(2))
                   CY(3) = YY(2)
                   CX(4) = CX(3)
                   CY(4) = XMA(3)
                   CX(1) = CX(1) +  DECAL
                   CX(2) = CX(2) +  DECAL
                   CX(3) = CX(3) -  DECAL
                   CX(4) = CX(4) -  DECAL
                   CALL POLY2F(CX,CY,4,COULRF(COUL), COULRF(COUL),0) 
                END IF
                XFIN  = CX(4) + DECAL
            ELSE 
C               ------   TRAITS :
                CALL POLY2(XX,YY,2) 
            END IF
            IF ( TYPE .EQ. 2 .AND. NBRCOU .EQ. 1 )  THEN  
C               ------   TRAITS REMPLISSAGE :
                CX(1) = XX(1)  
                CY(1) = XMA(3)
                CX(2) = XX(1)
                CY(2) = YY(1)  
                CX(3) = XX(2)
                CY(3) = YY(2)
                CX(4) = XX(2)
                CY(4) = XMA(3)
                CALL POLY2F(CX,CY,4,COULRF(COUL),COULRF(COUL),0)
            END IF
            JINTER = JINTER + 1
    1    CONTINUE 
         CALL DRAW3(0)
         CALL LIGH3(-1,-1,COULRF(-2))
      END IF
C
      IF ( TYPE .EQ. -1  .OR. TYPE .EQ. 1 ) THEN  
C        ---   TYPE = -1, 1
C        ---   TRACE AUX SYMBOLES   ---
         CALL DRAW3(TRAIT)
         CALL LIGH3(-1,-1,COULRF(COUL))
         NUMSYM = SYMB
         IF( TAIL .EQ. 1 ) THEN                                     
            TAILLE = 0.333
         ELSE IF ( TAIL .EQ. 2 ) THEN                               
            TAILLE = 0.667
         ELSE IF ( TAIL .EQ. 3 ) THEN
            TAILLE = 1.00
         ELSE
            TAILLE = 0.165                                         
         ENDIF                                                      
         CALL DRW3TX(TAILLE,0.,0)                                   
         EPAIS = 0.25 * FLOAT( IEPAI(NUMCOU) )                      
         CALL THICK(EPAIS)                                          
         DO 2 I=NP1,NP2
            XX(1) = VX(I)
            YY(1) = VY(I)
C           ---   CLIP   ---
            IF ( XX(1) .LT. XMIZ(IMA) ) GO TO 2
            IF ( XX(1) .GT. XMAZ(IMA) ) GO TO 2
            IF ( YY(1) .LT. YMIZ(IMA) ) GO TO 2
            IF ( YY(1) .GT. YMAZ(IMA) ) GO TO 2
C           ------   ECHELLE LINEAIRE OU LOG10   ---
            IF ( IOPTRA(5) .EQ. 1 ) THEN
               XX(1) = LOG10(XX(1))
            ELSE IF ( IOPTRA(5) .EQ. 2 ) THEN
               YY(1) = LOG10(YY(1))
            ELSE IF ( IOPTRA(5) .EQ. 3 ) THEN
               XX(1) = LOG10(XX(1))
               YY(1) = LOG10(YY(1))
            END IF
            IF (INTERV.LT.0) THEN
              IF(I.EQ.NP1.OR.I.EQ.NP2.OR.MOD(I-1,ABS(INTERV)).EQ.0)THEN
                CALL SYMB2(XX(1),YY(1),1,NUMSYM,LUXE,0)
              ENDIF
            ELSE
               CALL SYMB2(XX(1),YY(1),1,NUMSYM,LUXE,0)
            ENDIF
    2    CONTINUE
      END IF
      CALL LIGH3(-1,-1,COULRF(-2))
      CALL DRW3TX(0.33,0.,0)
      CALL DRAW3(0)
      IF ( NUMCOU .EQ. NBRCOU ) THEN
C     ------   TRACE DES AXES ET DES GRADUATIONS        ------
        IN = NUMERO
        EPAIS = 0.25 * FLOAT( IOPTRA(2) )                             
        EPAIS0 = 0.6 * EPAIS                                           
        CALL THICK(EPAIS0)                                             
C        ------   ECHELLE LINEAIRE OU LOG10   ---
        XDEB = XMIZ(IMA)
        YDEB = YMIZ(IMA)
        XFIN = XMAZ(IMA)
        YFIN = YMAZ(IMA)
        IF ( IOPTRA(5) .EQ. 1 ) THEN
            XDEB = LOG10(XDEB)
            XFIN = LOG10(XFIN)
         ELSE IF ( IOPTRA(5) .EQ. 2 ) THEN
            YDEB = LOG10(YDEB)
            YFIN = LOG10(YFIN)
         ELSE IF ( IOPTRA(5) .EQ. 3 ) THEN
            XDEB = LOG10(XDEB)
            XFIN = LOG10(XFIN)
            YDEB = LOG10(YDEB)
            YFIN = LOG10(YFIN)
         END IF
         CALL TRAAXE(IOPTRA,NUMERO,XDEB,YDEB,XFIN,YFIN,
     +        XMIF(IFEN)  ,YMIF(IFEN)  ,XMAF(IFEN)  ,YMAF(IFEN)  ,
     +        XMIM(IN,IMA) ,YMIM(IN,IMA) ,XMAM(IN,IMA) ,YMAM(IN,IMA)) 
C     ------   TRACE DU CADRE DE LA ZONE DU DESSIN      ------
         IF ( IEZOOM .NE. 2  .AND.  IEZOOM .NE. 4 ) THEN
C           COULEUR DES LIMITS
            CALL LIGH3(-1,-1,COULRF(-2))
            CALL THICK(0.5)
            CALL LIMITS(0)
         END IF
         CALL THICK(0.01)
C     ----------      LEGENDE      ------------------------------------
         IF ( IELEG .EQ. 0 ) THEN
            IELEG = IELEGS
            RETURN
         END IF
         IELEG = IELEGS
         CALL THICK(0.01)
         ILEG = 1
         CALL TRACLE(IOPTRA,ILEG,NBRCOU)
         ILEG = 2
         CALL TRACLE(IOPTRA,ILEG,NBRCOU)
      END IF
      END  
