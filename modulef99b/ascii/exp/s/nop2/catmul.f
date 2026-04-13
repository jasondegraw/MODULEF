      SUBROUTINE CATMUL (P,H,REFS,REFA,N,NDIM,
     +                    POUT,HOUT,RFSOUT,RFAOUT,NBMAX,NB)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT :  CATMULL 
C     ---
C     IN :  N POINTS DE 1 A N  : P(NDIM,0:N+1) ET H 
C     --    EN 0 ET N+1 DEUX POINTS VIRTUELS POUR LES TANGENTES
C          AUX EXTREMITES. 
C          REFA ET REFS : REFERENCES (ARETES SOMMETS)
C     OUT : NB (EN PRINCIPE NBMAX) POUT(NDIM,NB)  ET HOUT 
C     ---   RFAOUT, RFSOUT :   REFERENCES
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : E.S. INRIA 1993
C     .........................................................
      INTEGER N,NDIM,NBMAX,NB
      REAL P(NDIM,0:N+1),POUT(NDIM,NBMAX)
      REAL H(0:N+1),HOUT(NBMAX) 
      INTEGER REFS(0:N+1),REFA(0:N+1)
      INTEGER RFSOUT(NBMAX),RFAOUT(NBMAX)
      REAL M(4,4),W(4,3),C(3),T,STEP
      INTEGER I,J,L,K,ND,NU
      REAL D,DIST,PIVOT(2)
      DATA M/-1. ,  3. , -3. , 1.
     &      , 2. , -5. ,  4. ,-1.
     &      ,-1. ,  0. ,  1. , 0.
     &      , 0. ,  2. ,  0. , 0./ 
C           
C      P(T)= 0.5 * | T**3 T**2 T 1 |  M  | P0 |
C                                        | P1 |   
C                                        | P2 |   
C                                        | P3 |   
C
C     P(0)=P1; P(1)=P2; P'(0)=(P2-P0)/2; P'(1)=(P3-P1)/2
C     
      IF ( N .GT. (NBMAX+2)/2) THEN
C         ------------------------------------------------------------
C         ---     CONSTRUCTION DES NBMAX ECHANTILLONS A PARTIR     --- 
C         ---     DES N POINTS DE CONTROLE  ( N > (NBMAX+2)/2 )    ---
C         ------------------------------------------------------------ 
          PRINT *,' %% CATMUL : NBMAX N ',NBMAX,N
C          PRINT *,' %% CATMUL : CAS NOUVELLEMENT TRAITE '
C          CALL TILT
          EPSR = 1.E-06
          D=0.
          DO I=1,N-1
             D=D+SQRT((P(1,I)-P(1,I+1))**2+(P(2,I)-P(2,I+1))**2)
          ENDDO
          STEP=D/(NBMAX-1)
          KDEB=1
          POUT(1,1)=P(1,1)
          POUT(2,1)=P(2,1)
          RFSOUT(1)=REFS(1)
          RFAOUT(1)=REFA(1)
          HOUT(1)=H(1)
          PIVOT(1)=P(1,1)
          PIVOT(2)=P(2,1)
          IPIVOT=0
          NB=1
 9        CONTINUE
          DO 8 K=KDEB,N-1  
                  IF ( IPIVOT .EQ. K ) THEN  
                     DIST = 0.
                  ELSE
                     DIST = SQRT( ( PIVOT(1) - P(1,K) )**2 
     +                    +       ( PIVOT(2) - P(2,K) )**2 )
                  END IF
                  HK1 = SQRT( ( PIVOT(1) - P(1,K+1) )**2 
     +                +       ( PIVOT(2) - P(2,K+1) )**2 )
                  IF ( STEP .GE. DIST .AND. STEP .LT. HK1 ) THEN 
                     IF ( IPIVOT .EQ. K ) THEN
                       DIST = SQRT( ( PIVOT(1) - P(1,K) )**2 
     +                      +       ( PIVOT(2) - P(2,K) )**2 )
                       ALPHA = ( DIST + STEP ) /  
     +                         SQRT( (P(1,K+1)-P(1,K))**2
     +                            +  (P(2,K+1)-P(2,K))**2 )
                     ELSE
                       ALPHA = (STEP - DIST) / (HK1 - DIST )
                     ENDIF
                     NB = NB + 1  
C                     PRINT *,' %% CATMUL : NB ',NB
C                     PRINT *,' %% CATMUL : ALPHA ',ALPHA
C                     PRINT *,' %% CATMUL : K ',K
                     IF ( ALPHA .LT. EPSR ) THEN
                        ALPHA = 0.
                     ELSE IF ( ALPHA .GT. 1. - EPSR ) THEN
                        ALPHA = 1.
                     END IF
                     POUT(1,NB) =  P(1,K) 
     +                          - ALPHA * (P(1,K) - P(1,K+1))
                     POUT(2,NB) =  P(2,K)   
     +                          - ALPHA * (P(2,K) - P(2,K+1))
                     HOUT(NB)=H(K)-ALPHA*(H(K)-H(K+1))
                     RFSOUT(NB)=REFA(K)
                     RFAOUT(NB)=RFSOUT(NB)
                     KDEB=K
                     IPIVOT=K
                     PIVOT(1)=POUT(1,NB)
                     PIVOT(2)=POUT(2,NB)
                     GO TO 9
                  END IF
    8     CONTINUE
C          POUT(1,NB)=P(1,N)
C          POUT(2,NB)=P(2,N)
C          RFSOUT(NB)=REFS(N)
C          RFAOUT(NB)=REFA(N-1)
C          HOUT(NB)=H(N)
          PRINT *,' %% CATMUL : NB ',NB
      
      ELSE

C         ------------------------------------------------------------
C         ---     CONSTRUCTION DES NBMAX ECHANTILLONS A PARTIR     --- 
C         ---     DES N POINTS DE CONTROLE  ( N < (NBMAX+2)/2 )    ---
C         ------------------------------------------------------------
          NB   = 0                                              
          NU   = FLOAT(NBMAX-N+1)/FLOAT(N-1)
          STEP = 1./NU 
C
          DO 7 I=1,N-1
             DO 3 ND=1,NDIM
                DO 2 K=1,4
                   W(K,ND) = 0.
                   DO 1 L=1,4
                      W(K,ND) = W(K,ND) + M(L,K)*P(ND,I+L-2)
    1              CONTINUE
    2           CONTINUE
    3        CONTINUE
             T = 0
             DO 6 J=1,NU+1
                DO 4 ND=1,NDIM
                   C(ND)=(T**3*W(1,ND)+T**2*W(2,ND)+T*W(3,ND)
     +                  +W(4,ND))*0.5 
    4           CONTINUE
                NB = NB + 1
                DO 5 ND=1,NDIM
                   POUT(ND,NB) = C(ND)
    5           CONTINUE
                IF ( J .EQ. 1 ) THEN
                   RFSOUT(NB) = REFS(I)
                ELSE IF ( J .EQ. NU+1 ) THEN
                   RFSOUT(NB) = REFS(I+1)
                ELSE
                   RFSOUT(NB) = REFA(I)
                END IF 
                IF ( I .NE. N-1  .OR. J .NE. NU+1 ) THEN
                   RFAOUT(NB) = REFA(I) 
                END IF
                HOUT(NB) = T*H(I+1) + (1.-T)*H(I)
                T = T + STEP
    6        CONTINUE
    7      CONTINUE
C          DO I=0,N+1
C          PRINT *,' I ',I,' P IN ',P(1,I),P(2,I),REFS(I),REFA(I) 
C          ENDDO
C          DO I=1,NB
C          PRINT *,' I ',I,' P OUT ',POUT(1,I),POUT(2,I),HOUT(I),
C     +              RFSOUT(I),RFAOUT(I)       
C          ENDDO

      ENDIF

      END     

