#include <stdint.h>
#include <stdarg.h>
#include <malloc.h>
#include <string.h>
#include <strings.h>

#include "ndarray.h"


NDArray *ndarray_new(int n, intptr_t *dims, intptr_t elem_bytes, uint8_t *ptr)
{
    if(n > MAX_DIMS || n <= 0)
    {
	return NULL;
    }
    
    NDArray *nda = (NDArray *) malloc(sizeof(NDArray));

    if(!nda)
    {
	return NULL;
    }

    intptr_t num_elems = dims[0];
    for(int i = 1; i < n; i++)
    {
	num_elems *= dims[i];
    }

    nda->ndim = n;
    nda->num_elems = num_elems;
    nda->elem_bytes = elem_bytes;
    nda->size = num_elems * elem_bytes;
    nda->free_data = false;

    if(ptr)
    {
	nda->dataptr = ptr;
    }
    else
    {
	nda->dataptr = (uint8_t *) malloc(nda->size);
	nda->free_data = true;
	if(!(nda->dataptr))
	{
	    free(nda);
	    return NULL;
	}
	/* seems safest to always memset allocated data */
	memset(nda->dataptr, 0, nda->size);
    }
    
    nda->dims = malloc(n * sizeof(intptr_t));
    if(!(nda->dims))
    {
	if(!ptr) free(nda->dataptr);
	free(nda);
	return NULL;
    }

    memcpy(nda->dims, dims, n * sizeof(intptr_t));

    /* safest to init the entire strides array, but is 0 a good value? */
    memset(nda->strides, 0, sizeof(nda->strides));
    nda->strides[n-1] = elem_bytes;
    for(int i = n-2; i >= 0; i--)
    {
	nda->strides[i] = nda->dims[i+1] * nda->strides[i+1];
    }
    
    return nda;
}

void ndarray_set_freedata(NDArray *nda, bool freedata)
{
    nda->free_data = freedata;
}

void ndarray_free(NDArray *nda)
{
    //printf("ndarray_free\n");
    if(nda)
    {
	//printf("ndarray_free do it!\n");
    	if(nda->free_data && nda->dataptr) free(nda->dataptr);
	if(nda->dims) free(nda->dims);
	free(nda);
    }
}

NDArray *ndarray_copy(NDArray *nda)
{
    NDArray *copy = (NDArray *) malloc(sizeof(NDArray));

    if(!copy)
    {
	return NULL;
    }

    copy->ndim = nda->ndim;
    copy->dims = malloc(copy->ndim * sizeof(intptr_t));
    if(!(copy->dims))
    {
	free(copy);
	return NULL;
    }
    memcpy(copy->dims, nda->dims, copy->ndim * sizeof(intptr_t));
    memcpy(copy->strides, nda->strides, sizeof(nda->strides));
    
    copy->num_elems = nda->num_elems;
    copy->elem_bytes = nda->elem_bytes;
    copy->size = nda->size;
    // always need to free since we are copying the data
    copy->free_data = true;

    copy->dataptr = (uint8_t *) malloc(copy->size);
    if(copy->dataptr == NULL)
    {
	free(copy->dims);
	free(copy);
	return NULL;
    }
    
    memcpy(copy->dataptr, nda->dataptr, copy->size);

    return copy;
}

bool valid_slice(Slice *slice, int dim_size)
{
    if(!slice ||
       (slice->stride <= 0) ||
       (slice->start < 0) ||
       (slice->end >= dim_size) ||
       (slice->start > slice->end))
	return false;

    return true;
}

intptr_t dims_m1_length(intptr_t *dims_m1, int nd_m1)
{
    intptr_t length = 1;
    
    for(int i = 0; i <= nd_m1; i++)
    {
	length *= dims_m1[i] + 1;
    }

    return length;
}

/* 
   Create a new iterator. If slices is NULL, the iterator will iterate over the whole array.

   Slice restrictions: stride must be > 0 (0 results in divide by zero)
   
   
*/
NDArrayIter *ndarray_iter_new(NDArray *nda, Slice *slices)
{
    if(!nda)
    {
	return NULL;
    }

    NDArrayIter *iter = (NDArrayIter *) malloc(sizeof(NDArrayIter));

    if(!iter)
    {
	return NULL;
    }


    iter->nd_m1 = nda->ndim - 1;
    iter->index = 0;
    iter->nda = nda;

    if(!slices)
    {
	iter->contiguous = true;
	iter->length = nda->num_elems;
	iter->cursor = nda->dataptr;

	memset(iter->coords, 0, sizeof(iter->coords));
	memset(iter->dims_m1, 0, sizeof(iter->dims_m1));
	memset(iter->strides, 0, sizeof(iter->strides));
	memset(iter->backstrides, 0, sizeof(iter->backstrides));
	memset(iter->slicestarts, 0, sizeof(iter->slicestarts));

	for(int i = iter->nd_m1; i >= 0; i--)
	{
	    iter->dims_m1[i] = nda->dims[i] - 1;
	    if(i == iter->nd_m1)
	    {
		iter->strides[i] = nda->elem_bytes;
	    }
	    else
	    {
		iter->strides[i] = nda->dims[i+1] * iter->strides[i+1];
	    }
	    iter->backstrides[i] = iter->dims_m1[i] * iter->strides[i];
	}
    }
    else
    {
	intptr_t nda_strides[MAX_DIMS] = {0};
	
	iter->contiguous = false;
	iter->length = 1;
	iter->cursor = nda->dataptr;
	
	for(int i = iter->nd_m1; i >= 0; i--)
	{
	    if(!valid_slice(&slices[i], nda->dims[i]))
	    {
		free(iter);
		return NULL;
	    }
	    iter->dims_m1[i] = (slices[i].end - slices[i].start) / slices[i].stride;
	    iter->coords[i] = 0;
	    if(i == iter->nd_m1)
	    {
		nda_strides[i] = nda->elem_bytes;
		iter->strides[i] = slices[i].stride * nda->elem_bytes;
	    }
	    else
	    {
		nda_strides[i] = nda->dims[i+1] * nda_strides[i+1];
		iter->strides[i] = slices[i].stride * nda_strides[i];
	    }
	    iter->backstrides[i] = iter->dims_m1[i] * iter->strides[i];
	    iter->slicestarts[i] = slices[i].start;
	    iter->length *= iter->dims_m1[i] + 1;
	    iter->cursor += slices[i].start * nda_strides[i];
	}
    }
    
    return iter;
}

void ndarray_iter_free(NDArrayIter *it)
{
    if(it)
    {
	free(it);
    }
}

// dim is a pointer to the dimension/axis to skip over in the iterator. first dimension is 0
// if dim points to -1, use the last dimension and set dim's value to it
NDArrayIter *ndarray_iter_new_all_but_axis(NDArray *nda, Slice *slices, int *dim)
{
    if(!nda)
    {
	return NULL;
    }

    // create iterator without using the slices (yet)
    NDArrayIter *iter = ndarray_iter_new(nda, NULL);

    if(!iter)
    {
	return NULL;
    }

    if(*dim == -1)
    {
	*dim = iter->nd_m1;
    }

    int skip_dim = *dim;

    if(slices)
    {
	intptr_t nda_strides[MAX_DIMS] = {0};
	
	// todo: can we keep it contiguous if skip_dim is 0?
	iter->contiguous = false;
	// recalculate length
	iter->length = 1;
	// since we are skipping a dimension, there will be one less slice than there are dimensions
	int slice_idx = iter->nd_m1 - 1;

	// apply the slices, skipping skip_dim
	for(int i = iter->nd_m1; i >= 0; i--)
	{
	    if(i != skip_dim)
	    {
		if(!valid_slice(&slices[slice_idx], nda->dims[i]))
		{
		    free(iter);
		    return NULL;
		}
		iter->dims_m1[i] = (slices[slice_idx].end - slices[slice_idx].start) / slices[slice_idx].stride;
		iter->coords[i] = 0;
		if(i == iter->nd_m1)
		{
		    nda_strides[i] = nda->elem_bytes;
		    iter->strides[i] = slices[slice_idx].stride * nda->elem_bytes;
		}
		else
		{
		    nda_strides[i] = nda->dims[i+1] * nda_strides[i+1];
		    iter->strides[i] = slices[slice_idx].stride * nda_strides[i];
		}
		iter->backstrides[i] = iter->dims_m1[i] * iter->strides[i];
		iter->slicestarts[i] = slices[slice_idx].start;
		iter->length *= iter->dims_m1[i] + 1;
		iter->cursor += slices[slice_idx].start * nda_strides[i];
		slice_idx--;
	    }
	    else
	    {
		if(i == iter->nd_m1)
		{
		    nda_strides[i] = nda->elem_bytes;
		}
		else
		{
		    nda_strides[i] = nda->dims[i+1] * nda_strides[i+1];
		}
		
		iter->coords[i] = 0;
		iter->dims_m1[i] = 0;
		iter->backstrides[i] = 0;
	    }
	}
    }
    else
    {
	// just adjust for skipped dimension
	iter->length = iter->length / (iter->dims_m1[skip_dim] + 1);
	iter->dims_m1[skip_dim] = 0;
	iter->backstrides[skip_dim] = 0;
	iter->contiguous = false;
    }
    
    return iter;
}

// axis is the dimension to insert a new axis at, first dimension is 0
// dimensions after axis are shifted up by one
NDArrayIter *ndarray_iter_new_add_axis(NDArray *nda, Slice *slices, int axis)
{
    if(!nda || (nda->ndim == MAX_DIMS))
    {
	return NULL;
    }
    
    // create iterator without using the slices (yet)
    NDArrayIter *iter = ndarray_iter_new(nda, NULL);

    if(!iter)
    {
	return NULL;
    }

    if(slices)
    {
	// not implemented
	printf("ndarray_iter_new_add_axis: slices arg not implemented!\n");
	return NULL;
    }
    else
    {
	iter->nd_m1 += 1;
	// shift dimensions after new axis by one
	for(int i = iter->nd_m1; i >= axis+1; i--)
	{
	    iter->dims_m1[i] = iter->dims_m1[i-1];
	    iter->strides[i] = iter->strides[i-1];
	    iter->backstrides[i] = iter->backstrides[i-1];
	}
	// new axis always has one element for now
	iter->dims_m1[axis] = 0;
	iter->strides[axis] = 0;
	iter->backstrides[axis] = 0;
	iter->contiguous = false;
    }
    
    return iter;
}

// specify the always_inline attribute so this gets inlined even at -O0
// prevents linker errors when debugging at -O0
inline bool ndarray_iter_more(NDArrayIter *it) __attribute__((always_inline));
inline bool ndarray_iter_more(NDArrayIter *it)
{
    return ((it->index + 1) < it->length);
}

// return false if iterator is finished
bool ndarray_iter_next(NDArrayIter *it)
{
    if(!ndarray_iter_more(it))
    {
	return false;
    }
    
    if(it->contiguous)
    {
	it->cursor += it->nda->elem_bytes;
	it->index++;
    }
    else
    {
	for(int i = it->nd_m1; i >= 0; i--)
	{
	    if(it->coords[i] < it->dims_m1[i])
	    {
		it->coords[i]++;
		it->cursor += it->strides[i];
		break;
	    }
	    else
	    {
		it->coords[i] = 0;
		it->cursor -= it->backstrides[i];
	    }
	}
	it->index++;
    }

    return true;
}

void ndarray_iter_reset(NDArrayIter *it)
{
    if(it->contiguous)
    {
	it->cursor = it->nda->dataptr;
	it->index = 0;
    }
    else
    {
	it->index = 0;
	memset(it->coords, 0, sizeof(it->coords));
	it->cursor = it->nda->dataptr;
	
	intptr_t nda_strides[MAX_DIMS] = {0};
	for(int i = it->nd_m1; i >= 0; i--)
	{
	    nda_strides[i] = (i == it->nd_m1) ? it->nda->elem_bytes : (it->nda->dims[i+1] * nda_strides[i+1]);
	    it->cursor += it->slicestarts[i] * nda_strides[i];
	}
    }
}

NDArrayIter *ndarray_iter_copy(NDArrayIter *iter)
{
    NDArrayIter *copy = (NDArrayIter *) malloc(sizeof(NDArrayIter));

    if(!copy)
    {
	return NULL;
    }

    copy->nd_m1 = iter->nd_m1;
    copy->index = iter->index;
    copy->length = iter->length;

    memcpy(copy->coords, iter->coords, sizeof(copy->coords));
    memcpy(copy->dims_m1, iter->dims_m1, sizeof(copy->dims_m1));
    memcpy(copy->strides, iter->strides, sizeof(copy->strides));
    memcpy(copy->backstrides, iter->backstrides, sizeof(copy->backstrides));
    memcpy(copy->slicestarts, iter->slicestarts, sizeof(copy->slicestarts));
    
    copy->nda = iter->nda;
    copy->cursor = copy->nda->dataptr + (iter->cursor - iter->nda->dataptr);
    copy->contiguous = iter->contiguous;
    
    return copy;
}

int ndarray_iter_write_file(NDArrayIter *it, FILE *out)
{
    int err = 0;
    int cnt = 0;
    
    if(out)
    {
	if(it->contiguous)
	{
	    int num_bytes = it->nda->elem_bytes * it->length;
	    cnt = fwrite(it->cursor, 1, num_bytes, out);
	    if(cnt != num_bytes)
	    {
		err = -2;
	    }
	}
	else
	{
	    int num_bytes = it->nda->elem_bytes; //it->strides[it->nd_m1];
	    do
	    {
		cnt = fwrite(it->cursor, 1, num_bytes, out);
		if(cnt != num_bytes)
		{
		    err = -2;
		    break;
		}
	    } while(ndarray_iter_next(it));
	}
    }
    else
    {
	err = -1;
    }
    
    return err;
}

NDArrayMultiIter *ndarray_multi_iter_new(int num, ...)
{
    va_list ap;

    NDArrayMultiIter *multi_iter = (NDArrayMultiIter *) malloc(sizeof(NDArrayMultiIter));

    if(!multi_iter)
    {
	return NULL;
    }

    multi_iter->nda = (NDArray **) malloc(sizeof(NDArray*) * num);
    if(!multi_iter->nda)
    {
	free(multi_iter);
	return NULL;
    }
    
    multi_iter->iter = (NDArrayIter **) malloc(sizeof(NDArrayIter*) * num);
    if(!multi_iter->iter)
    {
	free(multi_iter->nda);
	free(multi_iter);
	return NULL;
    }

    multi_iter->num = num;
    multi_iter->nd_m1 = 0;
    multi_iter->index = 0;
    multi_iter->length = 1;
    memset(multi_iter->dims_m1, 0, sizeof(multi_iter->dims_m1));
    
    NDArray **nda = multi_iter->nda;
    NDArrayIter **iter = multi_iter->iter;

    va_start(ap, num);
    for(int i = 0; i < num; i++)
    {
	nda[i] = va_arg(ap, NDArray *);
	iter[i] = ndarray_iter_new(nda[i], NULL);

	if(iter[i] == NULL)
	{
	    va_end(ap);
	    free(multi_iter->nda);
	    free(multi_iter->iter);
	    free(multi_iter);	    
	    return NULL;
	}
	
	// set iterator to non-contiguous so that it will use strides and backstrides we calculate here
	iter[i]->contiguous = false;
	
	// determine the multi iterator's output dimension
	if(iter[i]->nd_m1 > multi_iter->nd_m1)
	{
	    multi_iter->nd_m1 = iter[i]->nd_m1;
	}
    }
    va_end(ap);

    // walk through the iterators to figure out the output array's shape
    for(int i = 0; i < num; i++)
    {
	if(iter[i]->nd_m1 < multi_iter->nd_m1)
	{
	    // missing dimensions will be at the beginning and array's data will occupy the the final dimensions.
	    intptr_t diff = multi_iter->nd_m1 - iter[i]->nd_m1;
	    bcopy(&(iter[i]->dims_m1[0]), &(iter[i]->dims_m1[diff]), sizeof(intptr_t) * (iter[i]->nd_m1 + 1));
	    bcopy(&(iter[i]->strides[0]), &(iter[i]->strides[diff]), sizeof(intptr_t) * (iter[i]->nd_m1 + 1));
	    bcopy(&(iter[i]->backstrides[0]), &(iter[i]->backstrides[diff]), sizeof(intptr_t) * (iter[i]->nd_m1 + 1));

	    // fill in missing dimensions with broadcast dimensions and 0 strides
	    for(int j = 0; j < diff; j++)
	    {
		iter[i]->dims_m1[j] = 0;
		iter[i]->strides[j] = 0;
		iter[i]->backstrides[j] = 0;
	    }

	    iter[i]->nd_m1 = multi_iter->nd_m1;
	}

	for(int j = 0; j <= iter[i]->nd_m1; j++)
	{
	    if(iter[i]->dims_m1[j] > multi_iter->dims_m1[j])
	    {
		multi_iter->dims_m1[j] = iter[i]->dims_m1[j];
	    }
	}
    }

    multi_iter->length = dims_m1_length(multi_iter->dims_m1, multi_iter->nd_m1);	

    // now pass through each iterator and update based on the output shape
    for(int i = 0; i < num; i++)
    {
	for(int j = 0; j <= multi_iter->nd_m1; j++)
	{
	    if(iter[i]->dims_m1[j] == 0)
	    {
		iter[i]->dims_m1[j] = multi_iter->dims_m1[j];
		iter[i]->strides[j] = 0;
		iter[i]->backstrides[j] = 0;
	    }
	    else if(iter[i]->dims_m1[j] != multi_iter->dims_m1[j])
	    {
		ndarray_multi_iter_free(multi_iter);
		return NULL;
	    }
	}

	// recalculate iterator length in case it changed
	iter[i]->length = dims_m1_length(iter[i]->dims_m1, iter[i]->nd_m1);
    }

    return multi_iter;
}

/*
  Still needs to allocate new iterators because it shouldn't modify iterators passed as args
*/
NDArrayMultiIter *ndarray_multi_iter_new_from_iter(int num, ...)
{
    va_list ap;

    NDArrayMultiIter *multi_iter = (NDArrayMultiIter *) malloc(sizeof(NDArrayMultiIter));

    if(!multi_iter)
    {
	return NULL;
    }

    multi_iter->nda = (NDArray **) malloc(sizeof(NDArray*) * num);
    if(!multi_iter->nda)
    {
	free(multi_iter);
	return NULL;
    }
    
    multi_iter->iter = (NDArrayIter **) calloc(num, sizeof(NDArrayIter*));
    if(!multi_iter->iter)
    {
	free(multi_iter->nda);
	free(multi_iter);
	return NULL;
    }

    multi_iter->num = num;
    multi_iter->nd_m1 = 0;
    multi_iter->index = 0;
    multi_iter->length = 1;
    memset(multi_iter->dims_m1, 0, sizeof(multi_iter->dims_m1));
    
    NDArray **nda = multi_iter->nda;
    NDArrayIter **iter = multi_iter->iter;

    va_start(ap, num);
    for(int i = 0; i < num; i++)
    {
	iter[i] = ndarray_iter_copy(va_arg(ap, NDArrayIter *));
	if(iter[i] == NULL)
	{
	    va_end(ap);
	    ndarray_multi_iter_free(multi_iter);
	    return NULL;
	}
	nda[i] = iter[i]->nda;

	// set iterator to non-contiguous so that it will use strides and backstrides we calculate here
	iter[i]->contiguous = false;
	
	// determine the multi iterator's output dimension
	if(iter[i]->nd_m1 > multi_iter->nd_m1)
	{
	    multi_iter->nd_m1 = iter[i]->nd_m1;
	}
    }
    va_end(ap);

    // walk through the iterators to figure out the output array's shape
    for(int i = 0; i < num; i++)
    {
	if(iter[i]->nd_m1 < multi_iter->nd_m1)
	{
	    // missing dimensions will be at the beginning and array's data will occupy the the final dimensions.
	    intptr_t diff = multi_iter->nd_m1 - iter[i]->nd_m1;
	    bcopy(&(iter[i]->dims_m1[0]), &(iter[i]->dims_m1[diff]), sizeof(intptr_t) * (iter[i]->nd_m1 + 1));
	    bcopy(&(iter[i]->strides[0]), &(iter[i]->strides[diff]), sizeof(intptr_t) * (iter[i]->nd_m1 + 1));
	    bcopy(&(iter[i]->backstrides[0]), &(iter[i]->backstrides[diff]), sizeof(intptr_t) * (iter[i]->nd_m1 + 1));
	    
	    // fill in missing dimensions with broadcast dimensions and 0 strides
	    for(int j = 0; j < diff; j++)
	    {
		iter[i]->dims_m1[j] = 0;
		iter[i]->strides[j] = 0;
		iter[i]->backstrides[j] = 0;
	    }

	    iter[i]->nd_m1 = multi_iter->nd_m1;
	}

	for(int j = 0; j <= iter[i]->nd_m1; j++)
	{
	    if(iter[i]->dims_m1[j] > multi_iter->dims_m1[j])
	    {
		multi_iter->dims_m1[j] = iter[i]->dims_m1[j];
	    }
	}
    }

    multi_iter->length = dims_m1_length(multi_iter->dims_m1, multi_iter->nd_m1);	

    // now pass through each iterator and update based on the output shape
    for(int i = 0; i < num; i++)
    {
	for(int j = 0; j <= multi_iter->nd_m1; j++)
	{
	    if(iter[i]->dims_m1[j] == 0)
	    {
		iter[i]->dims_m1[j] = multi_iter->dims_m1[j];
		iter[i]->strides[j] = 0;
		iter[i]->backstrides[j] = 0;
	    }
	    else if(iter[i]->dims_m1[j] != multi_iter->dims_m1[j])
	    {
		ndarray_multi_iter_free(multi_iter);
		return NULL;
	    }
	}

	// recalculate iterator length in case it changed
	iter[i]->length = dims_m1_length(iter[i]->dims_m1, iter[i]->nd_m1);
    }

    return multi_iter;
}

/* 

   Warning: this will also free any iterators passed into ndarray_multi_iter_new_from_iter
*/
void ndarray_multi_iter_free(NDArrayMultiIter *mit)
{
    for(int i = 0; i < mit->num; i++)
    {
	ndarray_iter_free(mit->iter[i]);
    }
    
    free(mit->nda);
    free(mit->iter);
    free(mit);
}

/* 
   Frees the multi iterator struct but doesn't free the iterators used by it 
*/
void ndarray_multi_iter_free_except_iter(NDArrayMultiIter *mit)
{
    free(mit->nda);
    free(mit->iter);
    free(mit);
}

bool ndarray_multi_iter_next(NDArrayMultiIter *mit)
{
    
    for(int i = 0; i < mit->num; i++)
    {
	NDArrayIter *it = mit->iter[i];

	// advance iterator to next element by looping through the dimensions of the iterator
	for(int j = it->nd_m1; j >= 0; j--)
	{
	    if(it->coords[j] < it->dims_m1[j])
	    {
		it->coords[j]++;
		it->cursor += it->strides[j];
		break;
	    }
	    else
	    {
		it->coords[j] = 0;
		it->cursor -= it->backstrides[j];
	    }
	}
	it->index++;
    }

    mit->index++;
    
    return (mit->index < mit->length);
}

bool ndarray_shape_equal(NDArray *a, NDArray *b)
{
    if(a->ndim != b->ndim)
    {
	return false;
    }

    for(int i = 0; i < a->ndim; i++)
    {
	if(a->dims[i] != b->dims[i])
	{
	    return false;
	}
    }
    
    return true;
}

bool ndarray_data_equal(NDArray *a, NDArray *b)
{
    if((a->num_elems != b->num_elems) ||
       (a->size != b->size))
    {
	return false;
    }

    if(memcmp(a->dataptr, b->dataptr, a->size))
    {
	return false;
    }

    return true;
}
