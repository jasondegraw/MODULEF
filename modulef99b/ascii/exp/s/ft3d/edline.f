      SUBROUTINE EDLINE(NBMAX,NBCB,X,Y)
      REAL X(NBMAX),Y(NBMAX)
      INTEGER NBCB,NBMAX
C
C     EDIT LA COURBE X,Y AYANT NBCB POINTS INITIALEMENT
C        RENVOIE X,Y NBCB APRES MODIFICATIONS
C
      EXTERNAL DTP1SG
      REAL DTP1SG
      REAL DMIN,XM,P(2),P1(2),P2(2),D
      INTEGER I,INDEX,J,NB,NN
      CHARACTER*1 ICC
C
C
9998  CONTINUE
      CALL WCHARS('D POUR DETRUIRE LE POINT DESIGNE')                   #FR
      CALL WCHARS('P POUR INSERER EN PRECEDANT LE POINT DESIGNE')       #FR
      CALL WCHARS('S POUR INSERER EN SUIVANT LE POINT DESIGNE')         #FR
      CALL WCHARS('C POUR CHANGER LE POINT DESIGNE')                    #FR
      CALL WCHARS('I POUR INSERER DANS LE SEGMENT DESIGNE')             #FR
      CALL WCHARS('- POUR INVERSER LE SENS DE LA COURBE')               #FR
      CALL WCHARS('+ POUR COMPLEMENTER LA COURBE ')                     #FR
      CALL WCHARS('E POUR ELIMINER LES POINTS TROP PROCHES')            #FR
      CALL WCHARS('V POUR MISE A JOUR ECRAN')                           #FR
      CALL WCHARS('F POUR FIN DE MODIFS')                               #FR
      CALL WCHARS('H POUR HELP')                                        #FR
      CALL WCHARS('X POUR TOUT DETRUIRE')                               #FR
      CALL WCHARS('AUTRE CARACTERE POUR INSERER A LA SUITE')            #FR
c     CALL WCHARS('D TO SUPRESS THE DESIGNATED POINT')                  #GB
c     CALL WCHARS('P TO INSERT BEFORE THE DESIGNATED POINT ')           #GB
c     CALL WCHARS('S TO INSERT AFTER THE DESIGNATED POINT')             #GB
c     CALL WCHARS('C TO MOFIFY THE DESIGNATED POINT')                   #GB
c     CALL WCHARS('I TO INSERT IN THE DESIGNATED SEGMENT')              #GB
c     CALL WCHARS('- TO INVERS THE DIRECTION OF THE CURVE')             #GB
c     CALL WCHARS('+ TO COMPLEMENT THE CURVE ')                         #GB
c     CALL WCHARS('E TO SUPRESS POINTS TOO MUCH NEAR POINTS')           #GB
c     CALL WCHARS('V TO UPDATE THE SCREEN')                             #GB
c     CALL WCHARS('F END OF MODIFICATIONS')                             #GB
c     CALL WCHARS('H FOR HELP')                                         #GB
c     CALL WCHARS('X RESET ALL')                                        #GB
c     CALL WCHARS('ANY OTHER CHARACTER WILL INSERT IN FOLOWING')        #GB
C
9995  CONTINUE
      CALL WCHARS('ENTRER UNE COMMANDE')                                #FR
c     CALL WCHARS('ENTER A COMMAND')                                    #GB
      CALL GETXYC(P(1),P(2),ICC)
      IF(ICC.EQ.'D'.OR.ICC.EQ.'D')GOTO 101
      IF(ICC.EQ.'P'.OR.ICC.EQ.'P')GOTO 102
      IF(ICC.EQ.'S'.OR.ICC.EQ.'S')GOTO 103
      IF(ICC.EQ.'C'.OR.ICC.EQ.'C')GOTO 104
      IF(ICC.EQ.'I'.OR.ICC.EQ.'I')GOTO 105
      IF(ICC.EQ.'+')GOTO 108
      IF(ICC.EQ.'E'.OR.ICC.EQ.'E')GOTO 109
      IF(ICC.EQ.'X'.OR.ICC.EQ.'X')GOTO 110
      IF(ICC.EQ.'F'.OR.ICC.EQ.'F')RETURN
      IF(ICC.EQ.'V'.OR.ICC.EQ.'V')GOTO 1111
      IF(ICC.EQ.'H'.OR.ICC.EQ.'H')GOTO 9998
      IF(ICC.EQ.'-')GOTO 107
C     PAR DEFAUT ON INSERE A LA SUITE
      GOTO 106
 
101   CONTINUE
      IF(NBCB.LE.1)THEN
        NBCB=0
        GOTO 9995
      ENDIF
      CALL WCHARS('DETRUIR')
      DMIN=1.E+20
      DO 1011 I=1,NBCB
        D=SQRT((P(1)-X(I))**2+(P(2)-Y(I))**2)
        IF(D.LT.DMIN)THEN
          DMIN=D
          INDEX=I
        ENDIF
1011  CONTINUE
      DO 1012 I=INDEX,NBCB
        X(I)=X(I+1)
        Y(I)=Y(I+1)
1012  CONTINUE
      NBCB=NBCB-1
      GOTO 1111
C
102   CONTINUE
      CALL WCHARS('INSERER EN PRECEDANT')
      IF(NBCB.GE.NBMAX)THEN
        CALL WCHARS(
     +    'IMPOSSIBLE: VOUS AVEZ ATTEINT LE MAX DE POINTS')             #FR
c    +    'IMPOSSIBLE: YOU REACH THE MAXIMUM NUMBER OF POINTS')         #GB
        GOTO 9995
      ENDIF
      DMIN=1.E+20
      DO 1021 I=1,NBCB
        D=SQRT((P(1)-X(I))**2+(P(2)-Y(I))**2)
        IF(D.LT.DMIN)THEN
          DMIN=D
          INDEX=I
        ENDIF
1021  CONTINUE
 
1024  CONTINUE
      NN=NBCB-INDEX+1
      DO 1022 I=1,NN
        J=NBCB-I+1
        X(J+1)=X(J)
        Y(J+1)=Y(J)
1022  CONTINUE
      NBCB=NBCB+1
1023  CONTINUE
      CALL GETXY(X(INDEX),Y(INDEX))
      CALL MOV2TO(X(MAX(INDEX-1,1)),Y(MAX(INDEX-1,1)))
      CALL LIN2TO(X(INDEX),Y(INDEX))
      CALL LIN2TO(X(MIN(INDEX+1,NBCB)),Y(MIN(INDEX+1,NBCB)))
      GOTO 9995
C
1025  CONTINUE
      INDEX=1
1026  CONTINUE
      NBCB=1
      GOTO 1023
C
103   CONTINUE
      CALL WCHARS('INSERER EN SUIVANT')                                 #FR
c     CALL WCHARS('INSERT IN FOLOWING')                                 #GB
      IF(NBCB.GE.NBMAX)THEN
        CALL WCHARS(
     +    'IMPOSSIBLE: VOUS AVEZ ATTEINT LE MAX DE POINTS')             #FR
c    +    'IMPOSSIBLE: YOU REACH THE MAXIMUM NUMBER OF POINTS')         #GB
        GOTO 9995
      ENDIF
      DMIN=1.E+20
      IF(NBCB.LT.1)GOTO 1025
      DO 1031 I=1,NBCB
        D=SQRT((P(1)-X(I))**2+(P(2)-Y(I))**2)
        IF(D.LT.DMIN)THEN
          DMIN=D
          INDEX=I
        ENDIF
1031  CONTINUE
      IF(INDEX.NE.NBCB)THEN
        INDEX=INDEX+1
        GOTO 1024
      ENDIF
      INDEX=INDEX+1
      NBCB=NBCB+1
      GOTO 1023
C
104   CONTINUE                                                        
      CALL WCHARS('CHANGER UN POINT')                                   #FR
c     CALL WCHARS('CHANGE A POINT')                                     #GB
      IF(NBCB.LT.1)GOTO 1025
      DMIN=1.E+20
      DO 1041 I=1,NBCB
        D=SQRT((P(1)-X(I))**2+(P(2)-Y(I))**2)
        IF(D.LT.DMIN)THEN
          DMIN=D
          INDEX=I
        ENDIF
1041  CONTINUE
      GOTO 1023
C
105   CONTINUE
      CALL WCHARS('INSERER DANS CE SEGMENT')                            #FR
c     CALL WCHARS('INSERT IN THAT SEGMENT')                             #GB
      IF(NBCB.GE.NBMAX)THEN
        CALL WCHARS(
     +    'IMPOSSIBLE: VOUS AVEZ ATTEINT LE MAX DE POINTS')             #FR
c    +    'IMPOSSIBLE: YOU REACH THE MAXIMUM NUMBER OF POINTS')         #GB
        GOTO 9995
      ENDIF
      IF(NBCB.LT.1)GOTO 1025
      IF(NBCB.LT.2)THEN
        INDEX=2
        NBCB=2
        GOTO 1026
      ENDIF
      DMIN=1.E+20
      DO 1050 I=1,NBCB-1
        P1(1)=X(I)
        P1(2)=Y(I)
        P2(1)=X(I+1)
        P2(2)=Y(I+1)
        D=DTP1SG(P,P1,P2)
        IF(D.LT.DMIN)THEN
          INDEX=I
          DMIN=D
        ENDIF
1050  CONTINUE
      INDEX=INDEX+1
      GOTO 1024
C
C
106   CONTINUE
C     INSERER A LA SUITE
      IF(NBCB.GE.NBMAX)THEN
        CALL WCHARS(
     +    'IMPOSSIBLE: VOUS AVEZ ATTEINT LE MAX DE POINTS')             #FR
c    +    'IMPOSSIBLE: YOU REACH THE MAXIMUM NUMBER OF POINTS')         #GB
        GOTO 9995
      ENDIF
      NBCB=NBCB+1
      X(NBCB)=P(1)
      Y(NBCB)=P(2)
      CALL MOV2TO(X(MAX(NBCB-1,1)),Y(MAX(NBCB-1,1)))
      CALL LIN2TO(X(NBCB),Y(NBCB))
      CALL TXT2D('F',1,X(NBCB),Y(NBCB))
      GOTO 9995
C
107   CONTINUE
      CALL WCHARS('INVERSION DE SENS DE LA COURBE')                     #FR
c     CALL WCHARS('INVERSION OF THE DIRECTION OF THE CURVE')            #GB
      DO 1070 I=1,NBCB/2
        XM=X(I)
        X(I)=X(NBCB-I+1)
        X(NBCB-I+1)=XM
        XM=Y(I)
        Y(I)=Y(NBCB-I+1)
        Y(NBCB-I+1)=XM
1070  CONTINUE
      GOTO 1111
C
108   CONTINUE
      CALL WCHARS('COMPLEMENTER LA COURBE')
      IF(NBCB.GE.NBMAX)THEN
        CALL WCHARS(
     +    'IMPOSSIBLE: VOUS AVEZ ATTEINT LE MAX DE POINTS')             #FR
c    +    'IMPOSSIBLE: YOU REACH THE MAXIMUM NUMBER OF POINTS')         #GB
        GOTO 9995
      ENDIF
      IF(NBCB.LT.2)THEN
      CALL WCHARS('IMPOSSIBLE: VOUS N''AVEZ PAS 2 POINTS SUR LA COURBE')#FR
c     CALL WCHARS('IMPOSSIBLE: YOU HAVE NOT 2 POINTS ON THE CURVE')     #GB
        GOTO 9995
      ENDIF
      CALL WCHARI(NBCB,' EST LE NOMBRE DE POINTS SUR LA COURBE')        #FR
c     CALL WCHARI(NBCB,' IS THE NUMBER OF POINTS ON THE CURVE')         #GB
      CALL RINTG(' COMBIEN EN VOULEZ VOUS DE PLUS?'                     #FR
c     CALL RINTG(' HOW MANY MORE POINTS DO YOU WANT?'                   #GB
     +    ,NB,0,NBMAX-NBCB)
      IF(NB.LE.0)GOTO 9995
      CALL CMPLMN(X,Y,NBCB,MIN(NB+NBCB,NBMAX))
      NBCB=MIN(NBCB+NB,NBMAX)
      GOTO 1111
C
109   CONTINUE
      CALL WCHARS('ELLIMINE LES POINTS TROP PROCHES')                   #FR
c     CALL WCHARS('SUPRESS TOO MUCH NEAR POINTS')                       #GB
      CALL RREAL('DONNEZ LA DISTANCE MIN DANS L''ESPACE UTILISATEUR'    #FR
c     CALL RREAL('GIVE THE MINIMUM DISTANCE IN USER SPACE'              #GB
     +   ,DMIN,0.,1.E+30)
      DMIN=DMIN*DMIN
      I=0
1090  CONTINUE
      I=I+1
      IF(I.LT.NBCB)THEN
        D=(X(I)-X(I+1))**2+(Y(I)-Y(I+1))**2
        IF(D.LE.DMIN)THEN
           DO 1091 J=I+2,NBCB
             X(J-1)=X(J)
             Y(J-1)=Y(J)
1091       CONTINUE
           NBCB=NBCB-1
           I=I-1
        ENDIF
        GOTO 1090
      ENDIF
      GOTO 1111
C
110   CONTINUE
      CALL WCHARS('DETRUIT TOUT')                                       #FR
c     CALL WCHARS('SUPRESS ALL')                                        #GB
      NBCB=0
      GOTO 1111
C
C     AFFICHAGE
1111  CONTINUE
      CALL CLEAN
      IF(NBCB.GE.1)THEN
        CALL TXT2D('D',1,X(1),Y(1))
        CALL TXT2D('F',1,X(NBCB),Y(NBCB))
      ENDIF
      IF(NBCB.GE.2)THEN
        CALL MOV2TO(X(1),Y(1))
        DO 1113 I=2,NBCB
          CALL LIN2TO(X(I),Y(I))
          CALL TXT2D('+',1,X(I),Y(I))
1113    CONTINUE
      ENDIF
      GOTO 9995
      END
