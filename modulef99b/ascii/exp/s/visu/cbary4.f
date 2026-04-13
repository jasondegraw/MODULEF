      subroutine cbary4(p1,p2,p3,p4,p0,cb)
      real p1(3),p2(3),p3(3),p4(3),p0(3)
      double precision cb(4)
c     renvoie dans cb les coordonnees barycentriques de p0
c     dans le tetraedre p1,p2,p3,p4

      double precision surf
      double precision t1,t2,t3,t4,t5,t7,t8,t9,t10,t11,t12,t14,t18,t19
     +      ,t21,t22,t23
      double precision t24,t26,t28,t29,t32,t34,t36,t37,t39,t40,t43,t44
     +      ,t45,t47,t49
      double precision t51,t53,t54,t56,t57,t58,t61,t62,t63,t64,t65,t67
     +      ,t69,t71,t72
      double precision t73,t74,t75,t77,t79,t82,t83,t84,t86,t87,t89,t90
     +      ,t91,t93,t94
      double precision t96,t97,t98,t121,t124,t128,t131,t137,t138,t59
       
        t1 = p1(2)
        t2 = p3(3)
        t3 = t1*t2
        t4 = p2(3)
        t5 = t1*t4
        t7 = p1(3)
        t8 = p2(2)
        t9 = t7*t8
        t10 = p3(2)
        t11 = t4*t10
        t12 = t7*t10
        t14 = t8*t2
        t18 = p2(1)
        t19 = t7*t18
        t21 = p3(1)
        t22 = t7*t21
        t23 = p1(1)
        t24 = t23*t2
        t26 = t4*t21
        t28 = t18*t2
        t29 = t23*t4
        t32 = t23*t8
        t34 = t18*t10
        t36 = t23*t10
        t37 = t1*t21
        t39 = t1*t18
        t40 = t8*t21
        t43 = t7*t34
        t44 = t23*t14
        t45 = t1*t26
        t47 = -t23*t11
        t49 = -t7*t40
        t51 = -t1*t28
        t53 = p4(1)
        t54 = t53*t4
        t56 = -t1*t54
        t57 = p4(2)
        t58 = t57*t21
        t59 = t7*t58
        t61 = -t57*t26
        t62 = t53*t2
        t63 = t1*t62
        t64 = p4(3)
        t65 = t64*t21
        t67 = -t1*t65
        t69 = t53*t10
        t71 = -t7*t69
        t72 = t53*t8
        t73 = t7*t72
        t74 = t53*t11
        t75 = t57*t18
        t77 = -t7*t75
        t79 = -t64*t34
        t82 = t64*t10
        t83 = t23*t82
        t84 = t64*t8
        t86 = -t23*t84
        t87 = t57*t2
        t89 = -t23*t87
        t90 = t64*t40
        t91 = t57*t28
        t93 = t57*t4
        t94 = t23*t93
        t96 = -t53*t14
        t97 = t64*t18
        t98 = t1*t97
        surf = (t56+t59+t61+t63+t67+t44+t71+t73+t74+t47+t77+t79+t83+t86+
     +  t89+t90+t43+t91+t94+t49+t96+t51+t98+t45)
        t121 = t1*t53
        t124 = t23*t57
        t128 = t7*t53
        t131 = t23*t64
        t137 = t1*t64
        t138 = t7*t57

        cb(1) = ((-t87-t84+t14+t82-t11+t93)*p0(1)
     +           +(t26-t65-t54+t97+t62-t28)*p0(2)
     +           +(t34-t69-t40+t72+t58-t75)*p0(3)
     +           +t74+t61+t91+t79+t96+t90)    /surf

        cb(2) = ((-t121-t36+t124+t37-t58+t69)*p0(3)
     +           +(t128+t65+t24-t22-t62-t131)*p0(2)
     +           +(t87-t82+t12-t3+t137-t138)*p0(1)
     +           +t67+t59+t71+t63+t83+t89)    /surf

        cb(3) = ((t5-t137-t93-t9+t138+t84)*p0(1)
     +        +(t19-t128-t97-t29+t131+t54)*p0(2)
     +        +(t32-t124-t72-t39+t121+t75)*p0(3)
     +        +t56+t94+t77+t73+t86+t98)       /surf

        cb(4) = ((t3-t5+t9+t11-t12-t14)*p0(1)
     +      +(-t19+t22-t24-t26+t28+t29)*p0(2)
     +      +(-t32-t34+t36-t37+t39+t40)*p0(3)
     +      +t43+t44+t45+t47+t49+t51)         /surf

      end
