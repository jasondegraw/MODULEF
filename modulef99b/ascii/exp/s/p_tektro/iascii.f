      INTEGER FUNCTION IASCII(C)
      CHARACTER*1 C
      CHARACTER*94 AS
      DATA AS/'{|"#$%&''()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVW
     1XYZ?\!^_abcdefghijklmnopqrstuvwxyz?}~'/
      DO 1 I = 1 , 94
          IF ( C .EQ. AS(I:I) ) THEN
               IASCII= I + 32
               RETURN
          END IF
    1 CONTINUE
C      (BLANC) -> 32
      IASCII= 32
      END
