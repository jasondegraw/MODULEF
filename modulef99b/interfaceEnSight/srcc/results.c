
/*
 *		    Copyright (c) 1994, 1995, 1996
 *	    Computational Engineering International, Inc.
 *			 All Rights Reserved.
 */

#include <stdio.h>
#include <string.h>
#include "eio.h"

static FILE *fp=NULL;

#define MAXGEOMETRY	128
#define MAXSCALAR	128
#define MAXVECTOR	128

static int numscl=0,numvec=0,numgeo=0;

struct {
    char *filename;
    char *varname;
} GeometryDescrip[MAXGEOMETRY],
  ScalarDescrip[MAXSCALAR],
  VectorDescrip[MAXVECTOR];


extern char *readDescrip(FILE *);
extern void writeDescrip(FILE *, char *);


/*
 * Write an EnSight scalar file from components
 */

int WriteRawScalar(char *fname,char *descrip,
		   char *varname,int num, float *dp) {
    register int i,numlines;

    if(fp != stdout && fp != NULL) fclose(fp);
    if(!fname) fp = stdout;
    else if((fp = fopen(fname,"w")) == NULL) return -1;

    writeDescrip(fp,descrip);

    if(EnSightFileType == ASCII) {
	numlines = num/6;
	for(i=0; i<numlines*6; i+=6)
	    fprintf(fp,"%12.5E%12.5E%12.5E%12.5E%12.5E%12.5E\n",
		    dp[i],dp[i+1],dp[i+2],dp[i+3],dp[i+4],dp[i+5]);

	if(i<num) {
	    while(i<num) fprintf(fp,"%12.5e",dp[i++]);
	    fprintf(fp,"\n");
	}	
    }
    else fwrite(dp,sizeof(float),num,fp);

    fclose(fp);

  /* Save file and variable names for results file output */
    if(!fname)
	ScalarDescrip[numscl].filename = strdup("<stdout>");
    else ScalarDescrip[numscl].filename = strdup(fname);
    ScalarDescrip[numscl].varname = strdup(varname);

    if(++numscl == MAXSCALAR) {
	fprintf(stderr,"Error: MAXSCALAR exceeded\n");
	return -1;
    }

    return 1;
}


/*
 * Write an EnSight scalar file from a Scalar type
 */

int WriteScalar(char *fname, Scalar *Scl) {
    register int i,numlines;

    if(fp != stdout && fp != NULL) fclose(fp);
    if(!fname) fp = stdout;
    else if((fp = fopen(fname,"w")) == NULL) return -1;

    writeDescrip(fp,Scl->descrip);

    if(EnSightFileType == ASCII) {	
	numlines = Scl->num/6;
	for(i=0; i<numlines*6; i+=6)
	    fprintf(fp,"%12.5E%12.5E%12.5E%12.5E%12.5E%12.5E\n",
		    Scl->scl[i],Scl->scl[i+1],Scl->scl[i+2],
		    Scl->scl[i+3],Scl->scl[i+4],Scl->scl[i+5]);

	if(i<Scl->num) {
	    while(i<Scl->num) fprintf(fp,"%12.5E",Scl->scl[i++]);
	    fprintf(fp,"\n");
	}	
    }
    else fwrite(Scl->scl,sizeof(float),Scl->num,fp);

    fclose(fp);

  /* Save file and variable names for results file output */
    if(!fname)
	ScalarDescrip[numscl].filename = strdup("<stdout>");
    else ScalarDescrip[numscl].filename = strdup(fname);
    ScalarDescrip[numscl].varname = strdup(Scl->varname);

    if(++numscl == MAXSCALAR) {
	fprintf(stderr,"Error: MAXSCALAR exceeded\n");
	return -1;
    }

    return 1;
}


/*
 * Allocate a new Scalar
 */

Scalar *newScalar(char *descrip, char *varname, int num) {
    Scalar *scl;

    allocate(scl,Scalar,1);

    if(descrip)
	scl->descrip = strdup(descrip);
    else scl->descrip = strdup("");

    if(varname)
	scl->varname = strdup(varname);
    else scl->varname = strdup("");

    if(num !=0) {
	allocate(scl->scl,float,num);
    }
    else scl->scl = (float *)NULL;

    scl->num = num;
    return scl;
}


/*
 * Free a Scalar
 */

void freeScalar(Scalar *scl) {
    if(scl->descrip) free(scl->descrip);
    if(scl->varname) free(scl->varname);
    if(scl->num != 0)
	free(scl->scl);
}


/*
 * Write an EnSight vector file from components
 */

int WriteRawVector(char *fname,char *descrip,
		   char *varname,int num, float *vp) {
    register int i,numlines;

    if(fp != stdout && fp != NULL) fclose(fp);
    if(!fname) fp = stdout;
    else if((fp = fopen(fname,"w")) == NULL) return -1;

    writeDescrip(fp,descrip);

    if(EnSightFileType == ASCII) {
	num *= 3;
	numlines = num/6;
	for(i=0; i<numlines*6; i+=6)
	    fprintf(fp,"%12.5E%12.5E%12.5E%12.5E%12.5E%12.5E\n",
		    vp[i],vp[i+1],vp[i+2],vp[i+3],vp[i+4],vp[i+5]);
	
	if(i<num) {
	    while(i<num)
		fprintf(fp,"%12.5E",vp[i++]);
	    fprintf(fp,"\n");
	}	
    }
    else fwrite(vp,sizeof(float),num*3,fp);

    fclose(fp);

  /* Save file and variable names for results file output */
    if(!fname)
	VectorDescrip[numvec].filename = strdup("<stdout>");
    else VectorDescrip[numvec].filename = strdup(fname);
    VectorDescrip[numvec].varname = strdup(varname);

    if(++numvec == MAXVECTOR) {
	fprintf(stderr,"Error: MAXVECTOR exceeded\n");
	return -1;
    }

    return 1;
}


/*
 * Write an EnSight vector file from a Vector type
 */

int WriteVector(char *fname, Vector *Vec) {
    register int i,numlines;

    if(fp != stdout && fp != NULL) fclose(fp);
    if(!fname) fp = stdout;
    else if((fp = fopen(fname,"w")) == NULL) return -1;

    writeDescrip(fp,Vec->descrip);

    if(EnSightFileType == ASCII) {
	Vec->num *= 3;
	numlines = Vec->num/6;
	for(i=0; i<numlines*6; i+=6)
	    fprintf(fp,"%12.5E%12.5E%12.5E%12.5E%12.5E%12.5E\n",
		    Vec->vec[i],Vec->vec[i+1],Vec->vec[i+2],
		    Vec->vec[i+3],Vec->vec[i+4],Vec->vec[i+5]);

	if(i<Vec->num) {
	    while(i<Vec->num)
		fprintf(fp,"%12.5E",Vec->vec[i++]);
	    fprintf(fp,"\n");
	}
    }
    else fwrite(Vec->vec,sizeof(float),Vec->num*3,fp);

    fclose(fp);

  /* Save file and variable names for results file output */
    if(!fname)
	VectorDescrip[numvec].filename = strdup("<stdout>");
    else VectorDescrip[numvec].filename = strdup(fname);
    VectorDescrip[numvec].varname = strdup(Vec->varname);

    if(++numvec == MAXVECTOR) {
	fprintf(stderr,"Error: MAXVECTOR exceeded\n");
	return -1;
    }

    return 1;
}


/*
 * Allocate a new Vector
 */

Vector *newVector(char *descrip, char *varname, int num) {
    Vector *vec;

    allocate(vec,Vector,1);

    if(descrip)
	vec->descrip = strdup(descrip);
    else vec->descrip = strdup("");

    if(varname)
	vec->varname = strdup(varname);
    else vec->varname = strdup("");

    if(num !=0) {
	allocate(vec->vec,float,num*3);
    }
    else vec->vec = (float *)NULL;

    vec->num = num;
    return vec;
}


/*
 * Free a Vector
 */

void freeVector(Vector *vec) {
    if(vec->descrip) free(vec->descrip);
    if(vec->varname) free(vec->varname);
    if(vec->num != 0)
	free(vec->vec);
}


/*
 * Read a scalar file
 */

Scalar *ReadScalar(char *fname, int num) {
    Scalar *Scl;
    int i,numlines;

    if(!fname) fp = stdin;
    else if((fp = fopen(fname,"r")) == NULL) return (Scalar *)NULL;

    Scl = newScalar(0,0,num);
    Scl->descrip = strdup(readDescrip(fp));

    if(EnSightFileType == ASCII) {
	numlines = num/6;
	for(i=0; i<numlines*6; i+=6)
	    fscanf(fp,"%12e%12e%12e%12e%12e%12e\n",
		   &(Scl->scl[i]),&(Scl->scl[i+1]),&(Scl->scl[i+2]),
		   &(Scl->scl[i+3]),&(Scl->scl[i+4]),&(Scl->scl[i+5]));

	if(i<num)
	    while(i<num) fscanf(fp,"%12e",&(Scl->scl[i++]));
    }
    else fread(Scl->scl,sizeof(float),Scl->num,fp);

    if(fp != stdin) fclose(fp);
    return Scl;
}


/*
 * Read a vector file
 */

Vector *ReadVector(char *fname, int num) {
    Vector *Vec;
    int i,numlines;

    if(!fname) fp = stdin;
    else if((fp = fopen(fname,"r")) == NULL) return (Vector *)NULL;

    Vec = newVector(0,0,num);
    Vec->descrip = strdup(readDescrip(fp));

    if(EnSightFileType == ASCII) {
	num *= 3;
	numlines = num/6;
	for(i=0; i<numlines*6; i+=6)
	    fscanf(fp,"%12e%12e%12e%12e%12e%12e\n",
		   &(Vec->vec[i]),&(Vec->vec[i+1]),&(Vec->vec[i+2]),
		   &(Vec->vec[i+3]),&(Vec->vec[i+4]),&(Vec->vec[i+5]));

	if(i<num)
	    while(i<num) fscanf(fp,"%12e",&(Vec->vec[i++]));
    }
    else fread(Vec->vec,sizeof(float),Vec->num*3,fp);

    if(fp != stdin) fclose(fp);
    return Vec;
}


/*
 * Save a geometry output filename for possible output
 * for a transient geometry results file.
 */ 

void SaveGeoFile(char *fname) {

    if(!fname)
	GeometryDescrip[numgeo].filename = strdup("<stdout>");
    else GeometryDescrip[numgeo].filename = strdup(fname);

    if(++numgeo == MAXGEOMETRY)
	fprintf(stderr,"Error: MAXGEOMETRY exceeded\n");
}


/*
 * Read an EnSight results file
 */

Result *ReadResults(char *fname) {
    Result *rp;
    int i;
    char buf[80],buf2[80];

    if(!fname) fp = stdin;
    else if((fp = fopen(fname,"r")) == NULL) return (Result *)NULL;

    allocate(rp,Result,1);

    fscanf(fp,"%d %d %d\n",&rp->nscl,&rp->nvec,&rp->geochange);
    fscanf(fp,"%d\n",&rp->nsteps);

    allocate(rp->time,float,rp->nsteps);
    for(i=0; i<rp->nsteps; i++)
	fscanf(fp,"%f\n",&rp->time[i]);

    if(rp->nsteps > 1)
	fscanf(fp,"%d %d\n",&rp->start,&rp->inc);
    else { rp->start = 0; rp->inc = 0; }

    if(rp->geochange) {
	fscanf(fp,"%s",buf);
	rp->geofname = strdup(buf);
    }

  /* Read scalar file descriptors */
    if(rp->nscl > 0) {
	allocate(rp->sclfname,char *,rp->nscl);
	allocate(rp->sclvname,char *,rp->nscl);
    }

    for(i=0; i<rp->nscl; i++) {
	fscanf(fp,"%s %s",buf,buf2);
	rp->sclfname[i] = strdup(buf);
	rp->sclvname[i] = strdup(buf2);
    }

  /* Read vector file descriptors */
    if(rp->nvec > 0) {
	allocate(rp->vecfname,char *,rp->nvec);
	allocate(rp->vecvname,char *,rp->nvec);
    }

    for(i=0; i<rp->nvec; i++) {
	fscanf(fp,"%s %s",buf,buf2);
	rp->vecfname[i] = strdup(buf);
	rp->vecvname[i] = strdup(buf2);
    }

    fclose(fp);
    return rp;
}


/*
 * Write an EnSight results file
 */

int WriteResults(char *fname, Result *rp) {
    int i;

    if(fp != stdout && fp != NULL) fclose(fp);

    if(!fname) fp = stdout;
    else if((fp = fopen(fname,"w")) == NULL) return -1;

    fprintf(fp,"%d %d %d\n%d\n",rp->nscl,rp->nvec,rp->geochange,rp->nsteps);
    for(i=0; i<rp->nsteps; i++)
	fprintf(fp,"%f\n",rp->time[i]);

    if(rp->nsteps > 1)	fprintf(fp,"%d %d\n",rp->start,rp->inc);
    if(rp->geochange)	fprintf(fp,"%s\n",rp->geofname);

    for(i=0; i<rp->nscl; i++)
	fprintf(fp,"%s %s\n",rp->sclfname[i],rp->sclvname[i]);
    for(i=0; i<rp->nvec; i++)
	fprintf(fp,"%s %s\n",rp->vecfname[i],rp->vecvname[i]);

    return 1;
}


/*
 * Write an EnSight results file based on prior scalar/vector writes
 */

int dumpResults(char *fname) {
    int i;

    if(fp != stdout && fp != NULL) fclose(fp);

    if(!fname) fp = stdout;
    else if((fp = fopen(fname,"w")) == NULL) return -1;

    fprintf(fp,"%d %d 0\n",numscl,numvec);
    fprintf(fp,"1\n0.0\n");			/* only 1 timestep */
    for(i=0; i<numscl; i++)
	fprintf(fp,"%s %s\n",
		ScalarDescrip[i].filename,ScalarDescrip[i].varname);
    for(i=0; i<numvec; i++)
	fprintf(fp,"%s %s\n",
		VectorDescrip[i].filename,VectorDescrip[i].varname);

    fclose(fp);
    return 1;
}


/* end results.c */
