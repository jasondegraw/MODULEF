/* Hack de JL Faraut (ESSI Sophia-Antipolis) pour pallier le pb
   de libXt.so.4.0 :   ld.so: Undefined symbol: __XtInherit */

void _XtInherit()
{
  extern void __XtInherit() ;
  __XtInherit() ;
}

