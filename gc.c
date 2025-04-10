#include <stdio.h>
#include <string.h>
#include <stdlib.h>
#include <stdint.h>
#include "gc.h"

typedef uint64_t SNAKEVAL;

void printHelp(FILE* out, SNAKEVAL val);
extern uint64_t NUM_TAG_MASK;
extern uint64_t CLOSURE_TAG_MASK;
extern uint64_t TUPLE_TAG_MASK;
extern uint64_t FWD_PTR_TAG_MASK;
extern uint64_t BOOL_TAG_MASK;
extern uint64_t NUM_TAG;
extern uint64_t BOOL_TAG;
extern uint64_t CLOSURE_TAG;
extern uint64_t TUPLE_TAG;
extern uint64_t FWD_PTR_TAG;
extern uint64_t NIL;
extern uint64_t tupleCounter;
extern uint64_t* STACK_BOTTOM;
extern uint64_t* FROM_S;
extern uint64_t* FROM_E;
extern uint64_t* TO_S;
extern uint64_t* TO_E;
extern SNAKEVAL printStack(SNAKEVAL val, uint64_t* rsp, uint64_t* rbp, uint64_t args);
extern uint64_t BOOL_TRUE;


void naive_print_heap(uint64_t* heap, uint64_t* heap_end) {
  for(uint64_t i = 0; i < 20; i += 1) {
    printf("  %lu/%p: %p (%lu)\n", i, (heap + i), (uint64_t*)(*(heap + i)), *(heap + i));
  }
  printf("\n");
}


/*
  Given the arity of a closure, returns the total bytes used to store the closure (inculding padding)

  Arguments: 
    arity: arity of the closure
*/
int get_total_closure_size(uint64_t arity) {
  uint64_t cur_heap_alignment = arity + 3; 
  if (cur_heap_alignment % 2 == 0) {
    return cur_heap_alignment;
  }
  return cur_heap_alignment + 1;
}


/*
  Given the size of a tuple, returns the total bytes used to store the tuple (inculding padding)

  Arguments: 
    size: size of the tuple
*/
int get_total_tuple_size(uint64_t size) {
  uint64_t cur_tuple_size = size + 1; 
  if (cur_tuple_size % 2 == 0) {
    return cur_tuple_size + 1;
  }
  return cur_tuple_size;
}


void smarter_print_heap(uint64_t* from_start, uint64_t* from_end, uint64_t* to_start, uint64_t* to_end) {
  printf("Printing out old heap\n");
  naive_print_heap(from_start, from_end);

  printf("Printing out new heap\n");
  naive_print_heap(to_start, to_end);
}


/*
  Copies a Garter value that is on the heap to the new heap, 
  but only if the value is heap-allocated and needs copying.

  Arguments:
    garter_val_addr: an item on the heap of some Garter value
                     It may or may not be a pointer to a heap-allocated value...
    heap_top: the location at which to begin copying, if any copying is needed

  Return value:
    The new location of the heap value

  Side effects:
    If the data needed to be copied, then this mutates the value of heap_top
 */
uint64_t copy_if_needed_heap_item(uint64_t garter_val_addr, uint64_t** heap_top) {

  // if it's a closure
  if ((garter_val_addr & CLOSURE_TAG_MASK) == CLOSURE_TAG) {
    // get the closure_addr
    // printf("COPYING CLOSURE IN HEAP\n");
    uint64_t* closure_addr = (uint64_t*)(garter_val_addr - CLOSURE_TAG);
    if (closure_addr == NULL) {
      return garter_val_addr;
    }

    // get the closure_addr
    if ((*closure_addr & FWD_PTR_TAG_MASK) == FWD_PTR_TAG) {
      uint64_t* thing_addr = (uint64_t*)(closure_addr[0] - FWD_PTR_TAG);
      garter_val_addr = (uint64_t)thing_addr | TUPLE_TAG;
      return garter_val_addr;
    }

    // copy the closure into the new heap
    uint64_t closure_free_vars = closure_addr[2];
    uint64_t total_closure_size = get_total_closure_size(closure_free_vars);
    size_t heap_allocation_size = total_closure_size * 8;
    // printf("COPYING CLOSURE IN HEAP\n");
    memcpy(*heap_top, closure_addr, heap_allocation_size);

    // update the garter_vall_addr with the value of heap_top
    garter_val_addr = (uint64_t)*heap_top | CLOSURE_TAG;

    // replace the value at the old_tuple_heap with a new forwarding pointer to heap_top
    uint64_t* new_forwarding_pointer = (uint64_t*)((uint64_t)*heap_top | CLOSURE_TAG);
    closure_addr = new_forwarding_pointer;

    // increment heap_top value
    *heap_top += total_closure_size;

    // for each item in the tuple at the new location, recursively call copy_if_needed
    uint64_t* new_location = (uint64_t*)(garter_val_addr - TUPLE_TAG);
    for (int i = 0; i < closure_free_vars + 4; i++) {
      uint64_t closure_item = new_location[i];
      new_location[i] = copy_if_needed_heap_item(closure_item, heap_top);
    }
  }

  // if it's a tuple
  else if ((garter_val_addr & TUPLE_TAG_MASK) == TUPLE_TAG) {
    // printf("COPYING TUPLE IN HEAP\n");

    // get the tuple_addr
    uint64_t* tuple_addr = (uint64_t*)(garter_val_addr - TUPLE_TAG);

    if (tuple_addr == NULL) {
      return garter_val_addr;
    }

    if ((*tuple_addr & FWD_PTR_TAG_MASK) == FWD_PTR_TAG) {
      uint64_t* thing_addr = (uint64_t*)(tuple_addr[0] - FWD_PTR_TAG);
      garter_val_addr = (uint64_t)thing_addr | TUPLE_TAG;
      return garter_val_addr;
    }

    // copy the tuple into the new heap
    uint64_t tuple_size = (tuple_addr[0] / 2);
    uint64_t total_tuple_size = get_total_tuple_size(tuple_size);
    size_t heap_allocation_size = total_tuple_size * 8;
    // printf("COPYING TUPLE IN HEAP\n");
    memcpy(*heap_top, tuple_addr, heap_allocation_size);

    // update the garter_val_addr with the value of heap_top
    garter_val_addr = (uint64_t)*heap_top | TUPLE_TAG;

    // replace the value at the old_tuple_heap with a new forwarding pointer to heap_top
    uint64_t* new_forwarding_pointer = (uint64_t*)((uint64_t)*heap_top | FWD_PTR_TAG);
    tuple_addr = new_forwarding_pointer;

    // increment heap_top value
    *heap_top += total_tuple_size;

    // for each item in the tuple at the new location, recursively call copy_if_needed
    uint64_t* new_location = (uint64_t*)(garter_val_addr - TUPLE_TAG);
    for (int i = 0; i < tuple_size; i++) {
      uint64_t tuple_value = new_location[i + 1];
      new_location[i + 1] = copy_if_needed_heap_item(tuple_value, heap_top);
    }
  }

  return garter_val_addr;
}


/*
  Copies a Garter value from the given address to the new heap, 
  but only if the value is heap-allocated and needs copying.

  Arguments:
    garter_val_addr: the *address* on the stack of some Garter value, which contains a Garter value,
                     i.e. a tagged word.  
                     It may or may not be a pointer to a heap-allocated value...
    heap_top: the location at which to begin copying, if any copying is needed

  Return value:
    The new top of the heap, at which to continue allocations

  Side effects:
    If the data needed to be copied, then this replaces the value at its old location (in the stack)
    with a forwarding pointer to its new location
 */
uint64_t* copy_if_needed(uint64_t* garter_val_addr, uint64_t* heap_top) {
  uint64_t thing_at_garter_addr = *garter_val_addr;
  if ((thing_at_garter_addr & CLOSURE_TAG_MASK) == CLOSURE_TAG) {
    // get the closure_addr
    uint64_t* closure_addr = (uint64_t*)(*garter_val_addr - CLOSURE_TAG);

    if (closure_addr == NULL) {
      return heap_top;
    }

    // copy the closure into the new heap
    uint64_t closure_free_vars = closure_addr[2];
    uint64_t total_closure_size = get_total_closure_size(closure_free_vars);
    size_t heap_allocation_size = total_closure_size * 8;
    // printf("COPYING CLOSURE\n");
    memcpy(heap_top, closure_addr, heap_allocation_size);

    // update the garter_vall_addr with the value of heap_top
    *garter_val_addr = (uint64_t)heap_top | CLOSURE_TAG;
    // printf("printing the new thing in the stack: ");
    // printHelp(stdout, (uint64_t)*garter_val_addr);
    // printf("\n");

    // replace the value at the old_tuple_heap with a new forwarding pointer to heap_top
    uint64_t new_forwarding_pointer = ((uint64_t)heap_top | FWD_PTR_TAG);
    closure_addr[0] = new_forwarding_pointer;
    // printf("printing the new thing in the stack: ");
    // printHelp(stdout, (uint64_t)*garter_val_addr);
    // printf("\n");

    // increment heap_top value
    heap_top += heap_allocation_size;

    // for each item in the tuple at the new location, recursively call copy_if_needed
    uint64_t* new_location = (uint64_t*)(*garter_val_addr - CLOSURE_TAG);
    for (int i = 0; i < closure_free_vars; i++) {
      uint64_t closure_item = new_location[i + 4];
      new_location[i + 4] = copy_if_needed_heap_item(closure_item, &heap_top);
      // printf("printing the new thing in the heap: ");
      // printHelp(stdout, (uint64_t)new_location[i + 4]);
    }
    // printf("printing the new_location: ");
    // printHelp(stdout, (uint64_t)new_location);
    // printf("\n");

    // printf("printing the new thing in the stack: ");
    // printHelp(stdout, (uint64_t)*garter_val_addr);
    // printf("\n");

    // printf("printing stack\n");
    // printStack(0, garter_val_addr, STACK_BOTTOM, 0);
    // printf("\n");
    // printf("\n");

  }

  // if it's a tuple
  else if ((thing_at_garter_addr & TUPLE_TAG_MASK) == TUPLE_TAG) {
    // get the tuple_addr
    uint64_t* tuple_addr = (uint64_t*)(*garter_val_addr - TUPLE_TAG);

    if (tuple_addr == NULL) {
      return heap_top;
    }

    // if it's a forwarding address
    if ((*tuple_addr & FWD_PTR_TAG_MASK) == FWD_PTR_TAG) {
      uint64_t* thing_addr = (uint64_t*)(tuple_addr[0] - FWD_PTR_TAG);
      return copy_if_needed(thing_addr, heap_top);
    }

    // copy the tuple into the new heap
    uint64_t tuple_size = (tuple_addr[0] / 2);
    uint64_t total_tuple_size = get_total_tuple_size(tuple_size);
    size_t heap_allocation_size = total_tuple_size * 8;
    // printf("COPYING TUPLE\n");
    memcpy(heap_top, tuple_addr, heap_allocation_size);

    // update the garter_vall_addr with the value of heap_top
    *garter_val_addr = (uint64_t)heap_top | TUPLE_TAG;

    // replace the value at the old_tuple_heap with a new forwarding pointer to heap_top
    uint64_t new_forwarding_pointer = ((uint64_t)heap_top | FWD_PTR_TAG);
    tuple_addr[0] = new_forwarding_pointer;

    // increment heap_top value
    heap_top += heap_allocation_size;

    // for each item in the tuple at the new location, recursively call copy_if_needed
    uint64_t* new_location = (uint64_t*)(*garter_val_addr - TUPLE_TAG);
    for (int i = 0; i < tuple_size + 1; i++) {
      uint64_t tuple_item = new_location[i];
      new_location[i] = copy_if_needed_heap_item(tuple_item, &heap_top);
    }
  }
  // printf("printing the new thing in the stack after everything: ");
  // printHelp(stdout, (uint64_t)*garter_val_addr);
  // printf("\n");
  return heap_top;
}

/*
  Implements Cheney's garbage collection algorithm.

  Arguments:
    bottom_frame: the base pointer of our_code_starts_here, i.e. the bottommost Garter frame (bottom of stack)
    top_frame: the base pointer of the topmost Garter stack frame (bottom of top function stack frame)
    top_stack: the current stack pointer of the topmost Garter stack frame (top of stack)
    from_start and from_end: bookend the from-space of memory that is being compacted (for printing i'm guessing)
    to_start: the beginning of the to-space of memory (pointer to new heap space)

  Returns:
    The new location within to_start at which to allocate new data
 */
uint64_t* gc(uint64_t* bottom_frame, uint64_t* top_frame, uint64_t* top_stack, uint64_t* from_start, uint64_t* from_end, uint64_t* to_start) {

  uint64_t* old_top_frame = top_frame;
  uint64_t* og_top_stack = top_stack;
  do {
    // CAREFULLY CONSIDER: do you need `top_stack + 1`?
    for (uint64_t* cur_word = top_stack + 1; cur_word < top_frame; cur_word++) {
      if (*cur_word == 1) {
        continue;
      }
      to_start = copy_if_needed(cur_word, to_start);
    }
    // printf("printing stack after an iteration\n");
    // printStack(0, og_top_stack, STACK_BOTTOM, 0);
    // printf("\n");
    // printf("\n");
    /* Shift to next stack frame:
     * [top_frame] points to the saved RBP, which is the RBP of the next stack frame,
     * [top_frame + 8] is the return address, and
     * [top_frame + 16] is therefore the next frame's stack-top
     */
    top_stack = top_frame + 2;
    old_top_frame = top_frame;
    top_frame = (uint64_t*)(*top_frame);
  } while (old_top_frame < bottom_frame); // Use the old stack frame to decide if there's more GC'ing to do
  // CAREFULLY CONSIDER: Should this be `<=` or `<`?
  // printf("printing stack before exiting GC\n");
  // printStack(0, og_top_stack, STACK_BOTTOM, 0);
  // printf("\n");
  // printf("\n");
  // after copying and GC'ing all the stack frames, return the new allocation starting point
  return to_start;       
}