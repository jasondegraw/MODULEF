      SUBROUTINE SYMB2(X,Y,N,NUMERO,LUXE,ILEG)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE LA COURBE X(1:N),Y(1:N) AVEC LE SYMBOLE NUMERO (MOD 10 )
C  ---   EN HARD ( LUXE = 0 ) OU EN SOFT ( LUXE = 1 )
C        ILEG = 0 ( TRACE DU DESSIN ) OU 1 ( TRACE DE LA LEGENDE )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  INRIA 1987
C  ...................................................................
      DIMENSION X(N),Y(N)
      INTEGER PILE
      CHARACTER*1 POL(0:7)
      CHARACTER*1 TEXTE
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
C     !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
C     ATTENTION : O MINUSCULE ET O MAJUSCULE EXISTENT ICI
C                 IDEM POUR X
C     !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
      DATA POL /'+' , '*' , 'o' , 'x' , '.' ,
     +          'O' , 'X' , '0' /
      IF ( LUXE .EQ. 0 ) THEN
         INDIC = MOD(NUMERO-1,8)
C        ---   SYMBOLE HARD   ---
         TEXTE = POL(INDIC)
         NBRE  = 1
         DO 1 J=1,N
            CALL TXT2D(TEXTE,NBRE,X(J),Y(J))
    1    CONTINUE
      ELSE
         INDIC = MOD(NUMERO,12)
C        ---   SYMBOLE SOFT   ---
         IF ( ILEG .EQ. 0 ) THEN
            IMA = PILE(NUMBER)
            DX = XMAM(NUMBER,IMA) - XMIM(NUMBER,IMA)
            DY = YMAM(NUMBER,IMA) - YMIM(NUMBER,IMA)
         ELSE
            DX = XMAF(2) - XMIF(2)
            DY = YMAF(2) - YMIF(2)
         END IF
         IF( ( DX.EQ.0.) .OR. ( DY.EQ.0.) ) THEN 
           CALL SZSCRN(XMIE,XMAE,YMIE,YMAE)  
           DIFFX = XMAE - XMIE      
           DIFFY = ( YMAE - YMIE )*0.6 
           DX = XMAE - ( XMIE + 0.7 * DIFFX )
           DY = YMAE - ( YMIE + 0.33 * DIFFY ) 
         ENDIF 
         DO 2 J=1,N
            CALL SYMSOF(INDIC,X(J),Y(J),DX,DY,ILEG)
    2    CONTINUE
      END IF
      END
