
/***********  INTERFACE DU FONT MANAGER FORTRAN ----> C  *************/

/***********  DONNEE SANS GARANTIE : IL SEMBLE QUE CE QUI EST UTILISE DANS LE
/*             PERIPHERIQUE MODULEF MARCHE MAIS QU'IL Y AIT DES BUGS DANS
/*             D'AUTRES FONCTIONS                           */
/*     DE PLUS ON N'A PAS TROUVE DE BIBLIOTHEQUE CORESPONDANTE SUR IBM RS6000 ...???? */
/*        ON NE L'UTILISE DONC PAS.    */


#include "gl.h"
#include "device.h"
#include "fmclient.h"
#include "varargs.h"
#include "underscore.h"

fmfonthandle  font0, thefont;
/*CENTRY*/

/* LIBRAIRIE du FM pour le FORTRAN */

call(fmfind)(sorte,va_alist)
char sorte[];
/* parametre sorte (de type char) qui determine le type de
font voulu, ex: Courier-Oblique) */
va_dcl
{
        va_list ap;
        int sorte_len;
        va_start(ap);
        sorte_len=va_arg(ap,int);
        sorte[sorte_len]='\0';
        fminit();
        if ((font0=fmfindfont(sorte)) == 0)
         exit(-1) ;
}

call(fmscal)(scale)
double scale;
{
        thefont=fmscalefont(font0,scale);
}

call(fmsetf)()
{
        fmsetfont(thefont);
}

call(fmprst)(text,va_alist)
char text[];
va_dcl
{
        va_list ap;
        int text_len;
        va_start(ap);
        text_len=va_arg(ap,int);
        text[text_len]='\0';
        fmprstr(text);
}

call(fmrota)(rot)
double rot;
{
        fmrotatepagematrix(rot);
}

call(fmmake)(matrix)
double matrix[3][2];
{
        thefont=fmmakefont(font0,matrix);
}

call(fmprin)(set)
int set;
{
        fmprintermatch(set);
}

call(fminpg)()
{
        fminitpagematrix();
}

call(fmsetp)(mat)
double mat[3][2];
{
        fmsetpagematrix(mat);
}

call(fmgetp)(mat)
double mat[3][2];
{
        fmgetpagematrix(mat);
}

call(fmscap)(scale)
double scale;
{
        fmscalepagematrix(scale);
}

call(fmrotp)(rot)
double rot;
{
        fmrotatepagematrix(rot);
}

call(fmconc)(mat)
double mat[3][2];
{
        fmconcatpagematrix(mat);
}

call(fmgetf)(info)
fmfontinfo *info;
{
        long retour;
        retour=fmgetfontinfo(thefont,info);
}

call(fmgetw)(fi)
fmglyphinfo *fi;
{
        long retour;
        retour=fmgetwholemetrics(thefont,fi);
}

call(fmgets)(str,width)
unsigned char *str;
long width;
{
        width=fmgetstrwidth(thefont,str);
}

call(fmgetc)(str,width)
unsigned char str;
long width;
{
        width=fmgetchrwidth(thefont,str);
}
  /*ENDCENTRY*/
