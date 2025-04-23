#include <stdio.h>
#include <stdlib.h>
#include <errno.h>
#include <stdint.h>
#include <string.h>
#include "gc.h"
#include <stdlib.h>
#include <stdbool.h>

typedef uint64_t SNAKEVAL;

extern SNAKEVAL our_code_starts_here(uint64_t* HEAP, int size) asm("?our_code_starts_here");
extern void error(uint64_t code, SNAKEVAL val) asm("?error");
extern SNAKEVAL set_stack_bottom(uint64_t* stack_bottom) asm("?set_stack_bottom");
extern SNAKEVAL print(SNAKEVAL val) asm("?print");
extern SNAKEVAL toSnakeString(SNAKEVAL val) asm("?toString");
extern SNAKEVAL toSnakeInt(SNAKEVAL val) asm("?toInt");
extern SNAKEVAL input() asm("?input");
extern SNAKEVAL printStack(SNAKEVAL val, uint64_t* rsp, uint64_t* rbp, uint64_t args) asm("?print_stack");
extern SNAKEVAL equal(SNAKEVAL val1, SNAKEVAL val2) asm("?equal");
extern SNAKEVAL concatString(SNAKEVAL str1, SNAKEVAL str2) asm("?concat");
extern SNAKEVAL getDictKeys(SNAKEVAL) asm("?getDictKeys");

extern uint64_t* try_gc(uint64_t* alloc_ptr, uint64_t amount_needed, uint64_t* first_frame, uint64_t* stack_top) asm("?try_gc");
extern uint64_t* HEAP_END asm("?HEAP_END");
extern uint64_t* HEAP asm("?HEAP");
extern SNAKEVAL getItem(SNAKEVAL heap_item, SNAKEVAL index) asm("?getItem");
extern SNAKEVAL checkValidDict(SNAKEVAL heap_item) asm("?checkValidDict");
char* toCString(SNAKEVAL val);
char* heap_item_tostring(SNAKEVAL *addr);
extern SNAKEVAL setItem(SNAKEVAL heap_item, SNAKEVAL index, SNAKEVAL new_value, SNAKEVAL parent_addr) asm("?setItem");

// STACK TAGS
const uint64_t NUM_TAG          = 0x0000000000000000;
const uint64_t BOOL_TAG         = 0x000000000000000F;
const uint64_t HEAP_TAG         = 0x0000000000000005;
const uint64_t CHAR_TAG         = 0x0000000000000007;
const uint64_t FWD_PTR_TAG      = 0x0000000000000003;

// CONSTANTS
const uint64_t BOOL_TRUE        = 0xFFFFFFFFFFFFFFFF;
const uint64_t BOOL_FALSE       = 0x7FFFFFFFFFFFFFFF;
const uint64_t NIL              = ((uint64_t)NULL | 0x1);

// HEAP METADATA
const uint64_t TUPLE_MD         = 0x0000000000000002;
const uint64_t STRING_MD        = 0x0000000000000004;
const uint64_t DICT_MD          = 0x0000000000000006;
const uint64_t CLOSURE_MD       = 0x000000000000000C;
const uint64_t APPEND_MD        = 0x000000000000000E;


// MASKS
const uint64_t NUM_TAG_MASK     = 0x0000000000000001;
const uint64_t BOOL_TAG_MASK    = 0x000000000000000F;
const uint64_t CHAR_TAG_MASK    = 0x000000000000000F;
const uint64_t FWD_PTR_TAG_MASK = 0x0000000000000007;
const uint64_t HEAP_TAG_MASK    = 0x0000000000000007;
const uint64_t TUPLE_MD_MASK    = 0x000000000000000F;
const uint64_t STRING_MD_MASK   = 0x000000000000000F;
const uint64_t DICT_MD_MASK     = 0x000000000000000F;
const uint64_t CLOSURE_MD_MASK  = 0x000000000000000F;
const uint64_t APPEND_MD_MASK   = 0x000000000000000F;


const uint64_t ERR_COMP_NOT_NUM      = 1;
const uint64_t ERR_ARITH_NOT_NUM     = 2;
const uint64_t ERR_LOGIC_NOT_BOOL    = 3;
const uint64_t ERR_IF_NOT_BOOL       = 4;
const uint64_t ERR_OVERFLOW          = 5;
const uint64_t ERR_GET_NOT_HEAP_ITEM = 6;
const uint64_t ERR_GET_LOW_INDEX     = 7;
const uint64_t ERR_GET_HIGH_INDEX    = 8;
const uint64_t ERR_NIL_DEREF         = 9;
const uint64_t ERR_OUT_OF_MEMORY     = 10;
const uint64_t ERR_SET_NOT_HEAP_ITEM = 11;
const uint64_t ERR_SET_LOW_INDEX     = 12;
const uint64_t ERR_SET_HIGH_INDEX    = 13;
const uint64_t ERR_CALL_NOT_CLOSURE  = 14;
const uint64_t ERR_CALL_ARITY_ERR    = 15;
const uint64_t ERR_INDEX_NOT_NUM     = 16;
const uint64_t ERR_UNPACK_TUPLE      = 17;
const uint64_t ERR_STR_NOT_CHAR      = 18;
const uint64_t ERR_KEY_NOT_STR       = 19;
const uint64_t ERR_KEY_MISSING       = 20;
const uint64_t ERR_STR_TO_INT        = 21;
const uint64_t ERR_FIND_NOT_DICT     = 22;
const uint64_t ERR_NOT_HEAP_ITEM     = 23;
const uint64_t ERR_SUB_FORMAT_STR    = 24;
const uint64_t ERR_DICT_GET_NOT_STR  = 25;
const uint64_t ERR_TO_INT            = 26;
const uint64_t ERR_CONCAT_NOT_STR    = 27;
const uint64_t ERR_NOT_DICT          = 28;
const uint64_t ERR_KEY_EXISTS        = 29;

size_t HEAP_SIZE;
uint64_t* STACK_BOTTOM;
uint64_t* HEAP;
uint64_t* HEAP_END;

SNAKEVAL set_stack_bottom(uint64_t* stack_bottom) {
  STACK_BOTTOM = stack_bottom;
  // printf("\nStack Bottom: %#018llx\t==>  ", (uint64_t)STACK_BOTTOM); fflush(stdout); 
  return 0;
}

uint64_t* FROM_S;
uint64_t* FROM_E;
uint64_t* TO_S;
uint64_t* TO_E;


// TODO: should probably abstract these check block functions 
SNAKEVAL append_block(SNAKEVAL heap_item) {
  if ((heap_item & HEAP_TAG_MASK) == HEAP_TAG) {
    SNAKEVAL* addr = (SNAKEVAL*)(heap_item - HEAP_TAG);
    if ((addr[0] & APPEND_MD_MASK) == APPEND_MD) {
      return BOOL_TRUE;
    }
  }
  return BOOL_FALSE;
}

SNAKEVAL dict_block(SNAKEVAL heap_item) {
  if ((heap_item & HEAP_TAG_MASK) == HEAP_TAG) {
    SNAKEVAL* addr = (SNAKEVAL*)(heap_item - HEAP_TAG);
    if ((addr[0] & DICT_MD_MASK) == DICT_MD) {
      return BOOL_TRUE;
    }
  }
  return BOOL_FALSE;
}


SNAKEVAL append_or_dict_block(SNAKEVAL heap_item) {
  if ((heap_item & HEAP_TAG_MASK) == HEAP_TAG) {
    SNAKEVAL* addr = (SNAKEVAL*)(heap_item - HEAP_TAG);
    if ((addr[0] & APPEND_MD_MASK) == APPEND_MD) {
      return BOOL_TRUE;
    }
    else if ((addr[0] & DICT_MD_MASK) == DICT_MD) {
      return BOOL_TRUE;
    }
  }
  return BOOL_FALSE;
}


/*
If the given SNAKEVAL represents a string heap item, return the address to the item on the heap.
Returns NIL if not given a string heap item, otherwise returns the address of the SNAKE-string.
*/
SNAKEVAL *untagString(SNAKEVAL val) {
  if (((val & HEAP_TAG_MASK) == HEAP_TAG)) {
    uint64_t* addr = (uint64_t*)(val & ~0x7ULL);
    if ((addr[0] & STRING_MD_MASK) == STRING_MD) {
      return addr;
    }
  }
  return (SNAKEVAL *)NIL;
}


/*
Create C-string representation of a SNAKEVAL 
*/
char* toCString(SNAKEVAL val) {  
  char string[512];
  string[0] = '\0';

  if (val == NIL) {
    snprintf(string, sizeof(string), "nil");
  }
  else if((val & NUM_TAG_MASK) == NUM_TAG) {
    snprintf(string, sizeof(string), "%ld", ((int64_t)val) >> 1);
  }
  else if(val == BOOL_TRUE) {
    snprintf(string, sizeof(string), "true");
  }
  else if(val == BOOL_FALSE) {
    snprintf(string, sizeof(string), "false");
  }
  else if((val & CHAR_TAG_MASK) == CHAR_TAG) {
    int ascii_val = val >> 4;
    char character = (char)ascii_val;
    snprintf(string, sizeof(string), "%c", character);
  }
  else if ((val & HEAP_TAG_MASK) == HEAP_TAG) {
    uint64_t* addr = (uint64_t*)(val & ~0x7ULL);  // clear tag bits
    return heap_item_tostring(addr);  // already allocates a buffer
  }
  else {
    snprintf(string, sizeof(string), "Unknown value: %#018llx", val);
  }
  char *buffer = malloc(strlen(string) + 1);
  if (buffer != NULL) {
    strcpy(buffer, string);
  }
  return buffer;
}


// Returns the index (not as a snakevalue). Calls on error if invalid index
int get_index_int(SNAKEVAL index, SNAKEVAL length, int get_command) {
  if ((index & NUM_TAG_MASK) != NUM_TAG) {
    error(ERR_INDEX_NOT_NUM, index);
  }
  int new_index = (index >> 1);
  int new_length = (length >> 1);
  if (new_index < 0) {
    if (get_command) {
      error(ERR_GET_LOW_INDEX, index);
    }
    error(ERR_SET_LOW_INDEX, index);
  }
  else if (new_index >= new_length) {
    if (get_command) {
      error(ERR_GET_HIGH_INDEX, index);
    }
    error(ERR_SET_HIGH_INDEX, index);
  }
  return new_index + 2;
}

SNAKEVAL getItem(SNAKEVAL heap_item, SNAKEVAL index) {

  if (heap_item == NIL) {
    error(ERR_NIL_DEREF, heap_item);
  }

  if ((heap_item & HEAP_TAG_MASK) != HEAP_TAG) {
    error(ERR_GET_NOT_HEAP_ITEM, heap_item);
  }

  SNAKEVAL* addr = (SNAKEVAL*)(heap_item - HEAP_TAG);
  if ((addr[0] & TUPLE_MD_MASK) == TUPLE_MD) {
    int new_index = get_index_int(index, addr[1], 1);
    return addr[new_index];
  }
  else if ((addr[0] & STRING_MD_MASK) == STRING_MD) {
    int new_index = get_index_int(index, addr[1], 1);
    return toSnakeString(addr[new_index]);
  }
  else if ((addr[0] & DICT_MD_MASK) == DICT_MD) {
    if ((index & HEAP_TAG_MASK) != HEAP_TAG) {
      error(ERR_DICT_GET_NOT_STR, index);
    }
    SNAKEVAL* index_addr = (SNAKEVAL*)(index - HEAP_TAG);
    if ((index_addr[0] & STRING_MD_MASK) != STRING_MD) {
      error(ERR_DICT_GET_NOT_STR, index);
    }
    int len = (int)addr[1];
    for (int i = 2; i < (len + 2); i = i + 2) {
      // if we reach an append block, recur on the append block
      if (append_block(addr[i]) == BOOL_TRUE) {
        return getItem(addr[i], index);
      }
      // not in append block, so just check if equal
      else if (equal(index, addr[i]) == BOOL_TRUE) {
        return addr[i + 1];
      }
    }
    error(ERR_KEY_MISSING, index);
  }

  else if ((addr[0] & APPEND_MD_MASK) == APPEND_MD) {
    if ((index & HEAP_TAG_MASK) != HEAP_TAG) {
      // TODO: MAKE NEW ERROR CODE
      error(ERR_DICT_GET_NOT_STR, index);
    }
    SNAKEVAL* index_addr = (SNAKEVAL*)(index - HEAP_TAG);
    if ((index_addr[0] & STRING_MD_MASK) != STRING_MD) {
      error(ERR_DICT_GET_NOT_STR, index);
    }
    int len = (int)addr[1];
    int i = 2;
    while (1) {
      if (addr[i] == NIL) {
        error(ERR_KEY_MISSING, index);
      }
      // if we reach an append block, recur on the append block
      else if (append_block(addr[i]) == BOOL_TRUE) {
        return getItem(addr[i], index);
      }
      // not in append block, so just check if equal
      else if (equal(index, addr[i]) == BOOL_TRUE) {
        return addr[i + 1];
      }
      i = i + 2;
    }
    error(ERR_KEY_MISSING, index);
  }

  else {
    error(ERR_GET_NOT_HEAP_ITEM, heap_item);
  }
}

typedef struct {
  SNAKEVAL key;
  SNAKEVAL value;
} SnakeEntry;

SNAKEVAL create_dictionary(SnakeEntry entry, int num_entries) {
  int total_blocks = num_entries * 2;
  int padding_blocks;
  if (total_blocks % 2 == 0) {
    padding_blocks = 1;
  }
  else {
    padding_blocks = 0;
  }
  int meta_blocks = 3 + padding_blocks;
  SNAKEVAL* snake_string = malloc(meta_blocks * sizeof(SNAKEVAL) + total_blocks * sizeof(SNAKEVAL));
  if (!snake_string) { error(ERR_OUT_OF_MEMORY, entry.key); }
  snake_string[0] = APPEND_MD;
  snake_string[1] = num_entries * 2;
  snake_string[2] = entry.key;
  snake_string[3] = entry.value;
  snake_string[4] = NIL;

  uint64_t new_addr =  (uint64_t)snake_string | HEAP_TAG;
  return new_addr;
}

SNAKEVAL setItem(SNAKEVAL heap_item, SNAKEVAL index, SNAKEVAL new_value, SNAKEVAL parent_dict) {
  if (heap_item == NIL) {
    error(ERR_NIL_DEREF, heap_item);
  }
  if ((heap_item & HEAP_TAG_MASK) != HEAP_TAG) {
    error(ERR_SET_NOT_HEAP_ITEM, heap_item);
  }
  SNAKEVAL* addr = (SNAKEVAL*)(heap_item - HEAP_TAG);
  if ((addr[0] & TUPLE_MD_MASK) == TUPLE_MD) {
    int new_index = get_index_int(index, addr[1], 0);
    addr[new_index] = new_value;
    return new_value;
  }
  else if ((addr[0] & STRING_MD_MASK) == STRING_MD) {
    error(ERR_SET_NOT_HEAP_ITEM, heap_item);
  }
  else if (((addr[0] & DICT_MD_MASK) == DICT_MD) || ((addr[0] & APPEND_MD_MASK) == APPEND_MD)) {
    if ((index & HEAP_TAG_MASK) != HEAP_TAG) {
      error(ERR_KEY_NOT_STR, index);
    }
    SNAKEVAL* index_addr = (SNAKEVAL*)(index - HEAP_TAG);
    if ((index_addr[0] & STRING_MD_MASK) != STRING_MD) {
      error(ERR_KEY_NOT_STR, index);
    }
    int len = (int)addr[1];
    // printf("length of dict: %d\n", len);
    for (int i = 2; i < (len + 2); i++) {
      // if we reach an append block, recur on the append block
      if (append_block(addr[i]) == BOOL_TRUE) {
        return setItem(addr[i], index, new_value, parent_dict);
      }
      // not in append block, so just check if equal
       if (equal(index, addr[i]) == BOOL_TRUE) {
        addr[i + 1] = new_value;
        return new_value;
      }
      i++;
    }
    // create a new dictionary and make the append_block point to the new dictionary
    SnakeEntry entry = {index, new_value};
    SNAKEVAL new_dict = create_dictionary(entry, 1);  
    
    SNAKEVAL* addr = (SNAKEVAL*)(heap_item - HEAP_TAG);
    int append_len = (int)addr[1];
    addr[1] = append_len + 2;
    addr[append_len + 2] = new_dict;
    // printf("length of append block: %d\n", (int)addr[1]);

    if (heap_item != parent_dict) {
      SNAKEVAL* parent_addr = (SNAKEVAL*)(parent_dict - HEAP_TAG);
      int parent_len = (int)parent_addr[1];
      parent_addr[1] = parent_len + 2;
      // printf("length of parent block: %d\n", (int)parent_addr[1]);
    }

    return getItem(parent_dict, index);
    
  }
  else {
    error(ERR_SET_NOT_HEAP_ITEM, heap_item);
  }
}

// assumes dict does not have an append block
// raises an error, otherwise returns the heap_item
SNAKEVAL checkValidDict(SNAKEVAL heap_item) {
  if (dict_block(heap_item) == BOOL_FALSE) {
    error(ERR_NOT_DICT, heap_item);
  }
  SNAKEVAL* addr = (SNAKEVAL*)(heap_item - HEAP_TAG);
  if ((addr[0] & DICT_MD_MASK) != DICT_MD) {
    error(ERR_NOT_DICT, heap_item);
  }
  int len = (int)addr[1];
  for (int i = 2; i < (len + 2); i++) {
    for (int j = i + 2; j < (len + 2); j ++) {
      if (equal(addr[i], addr[j]) == BOOL_TRUE) {
        error(ERR_KEY_EXISTS, addr[i]);
      }
      j++;
    }
    i++;
  }
  return heap_item;
}


typedef struct equal_cache {
  SNAKEVAL left;
  SNAKEVAL right;
} equal_cache;

int ensure_cache(equal_cache** p_cache, int last, int size, int needed) {
  int minneeded = last + needed;
  if (minneeded >= size) {
    int doubled = size * 2;
    int newsize = (doubled > minneeded) ? doubled : minneeded;
    equal_cache* newcache = (equal_cache*)realloc(*p_cache, newsize * sizeof(equal_cache));
    if (newcache != NULL) {
      *p_cache = newcache;
      return newsize;
    } else {
      fprintf(stderr, "Internal error while trying to compute equality\n");
      return 0;
    }
  }
  return size;
}

SNAKEVAL dict_equal(SNAKEVAL dict1, SNAKEVAL dict2) {
  SNAKEVAL dict1_keys = getDictKeys(dict1);
  SNAKEVAL dict2_keys = getDictKeys(dict2);

  uint64_t *addr_keys1 = (uint64_t *)(dict1_keys & ~0x7ULL);
  uint64_t *addr_keys2 = (uint64_t *)(dict2_keys & ~0x7ULL);

  int size1 = (int)addr_keys1[1] / 2;
  int size2 = (int)addr_keys2[1] / 2;
  if (size1 != size2) return BOOL_FALSE;

  for (int i = 0; i < size1; i++) {
      int tuple1_idx = i + 2;
      int dict1_idx = (i * 2) + 2;
      int found_key = 0;
      for (int j = 0; j < size2; j++) {
        if (found_key == 1) {
          break;
        }
        int tuple2_idx = j + 2;
        SNAKEVAL key1 = addr_keys1[tuple1_idx];
        SNAKEVAL key2 = addr_keys2[tuple2_idx];
        if (equal(key1, key2) == BOOL_TRUE) {
          found_key = 1;
          SNAKEVAL val1 = getItem(dict1, key1);
          SNAKEVAL val2 = getItem(dict2, key2);
          if (equal(val1, val2) == BOOL_FALSE) {
            return BOOL_FALSE;
          }
        }
      }
      if (!found_key) {
        return BOOL_FALSE;
      } 
  }
  return BOOL_TRUE;
}


SNAKEVAL equal(SNAKEVAL val1, SNAKEVAL val2) {
  int size = 100;
  equal_cache* cache = (equal_cache*)calloc(size, sizeof(equal_cache));
  int cur = 0;
  int last = 1;
  SNAKEVAL ans = BOOL_TRUE;
  cache[cur].left = val1;
  cache[cur].right = val2;
  while (cur < last) {
    val1 = cache[cur].left;
    val2 = cache[cur].right;
    cur++;
    if (val1 == val2) { continue; }
    if (val1 == NIL || val2 == NIL) { ans = BOOL_FALSE; break; }
    int found_cached = -1;
    for (int i = 0; i < cur - 1; i++) {
      if (cache[i].left == val1 && cache[i].right == val2) {
        found_cached = i;
        break;
      }
    }
    if (found_cached > -1) { continue; }

    if ((val1 & HEAP_TAG_MASK) == HEAP_TAG && (val2 & HEAP_TAG_MASK) == HEAP_TAG) {
      uint64_t *heap1 = (uint64_t*)(val1 - HEAP_TAG);
      uint64_t *heap2 = (uint64_t*)(val2 - HEAP_TAG);
      int len_actual = heap1[1];
      int in_dict = 1;
      if ((dict_block(val1) == BOOL_TRUE)  && (dict_block(val2) == BOOL_TRUE)) {
        return dict_equal(val1, val2);
      }
      
      // printf("estoy aqui!\n");
      if (heap1[0] != heap2[0]) { ans = BOOL_FALSE; break; }
      if (heap1[1] != heap2[1]) { ans = BOOL_FALSE; break; }
      len_actual = heap1[1] / 2;
      in_dict = 0;
    
      // the dictionary size is the # of keys (not the # of things stored in the heap
      size = ensure_cache(&cache, last, size, len_actual);
      if (size == 0) {
        free(cache);
        return BOOL_FALSE;
      }

      // store the number of indexes already look at (subtract if in append_block)
      int heap1_len = 0; 
      int heap2_len = 0; 
      for (int i = 2; i <= len_actual + 1; i++) {
        // if (append_block(heap1[i]) == BOOL_TRUE) {
        //   heap1 = (uint64_t*)(heap1[i] - HEAP_TAG);
        //   heap1_len = i + heap1_len - 2; 
        // }
        // if (append_block(heap2[i]) == BOOL_TRUE) {
        //   heap2 = (uint64_t*)(heap2[i] - HEAP_TAG);
        //   heap2_len = i + heap2_len - 2; 
        // }
        // printf("printing dict elements: \n");
        // print(heap1[i - heap1_len]);
        // print(heap2[i - heap2_len]);

        cache[last].left = heap1[i - heap1_len];
        cache[last].right = heap2[i - heap2_len];
        last++;
      }
      continue;
    }
    ans = BOOL_FALSE;
    break;
  }
  free(cache);
  return ans;
}

uint64_t tupleCounter = 0;

/*
Create the C-string representation of a SNAKEVAL heap item.
*/
char* heap_item_tostring(SNAKEVAL *addr) {
  char string[512];
  string[0] = '\0';
  size_t idx = 0;

  if ((addr[0] & TUPLE_MD_MASK) == TUPLE_MD) {
    // Check whether we've visited this tuple already
    if ((*addr & 0x8000000000000000) != 0) {
      idx += snprintf(string + idx, sizeof(string) - idx, "<cyclic tuple %d>", (int)(*addr & 0x7FFFFFFFFFFFFFFF));
    }
    else {
      int len = (int)addr[1]/2;
      idx += snprintf(string + idx, sizeof(string) - idx, "(");
      for (int i = 2; i <= len + 1; i++) {
        if (i > 2) idx += snprintf(string + idx, sizeof(string) - idx, ", ");

        // check if cyclic tuple 
        SNAKEVAL item = addr[i];
        SNAKEVAL* untagged_item = (SNAKEVAL*)(item - HEAP_TAG);
        if (untagged_item == addr) {
          idx += snprintf(string + idx, sizeof(string) - idx, "<cyclic tuple %d>", (int)(*addr & 0x7FFFFFFFFFFFFFFF) / 2);
        }
        else {
          char* item = toCString(addr[i]);
          idx += snprintf(string + idx, sizeof(string) - idx, "%s", item);
          free(item);
        }
      }
      if (len == 1) idx += snprintf(string + idx, sizeof(string) - idx, ",");
      idx += snprintf(string + idx, sizeof(string) - idx, ")");
    }
  }
  else if ((addr[0] & CLOSURE_MD_MASK) == CLOSURE_MD) {
    idx += snprintf(string + idx, sizeof(string) - idx,
    "<function: arity %lu, free vars %lu>", addr[1] / 2, addr[3] / 2);
}
  else if (((addr[0] & DICT_MD_MASK) == DICT_MD)) {
    int len = (int)addr[1];
    idx += snprintf(string + idx, sizeof(string) - idx, "{");

    for (int i = 2; i <= len + 1; i = i + 2) {
      if (i > 2) idx += snprintf(string + idx, sizeof(string) - idx, ", ");
      if (append_block(addr[i]) == BOOL_TRUE) {
        char *append_dict = toCString(addr[i]);
        idx += snprintf(string + idx, sizeof(string) - idx, "%s", append_dict);
        free(append_dict);
        break;
      }
      char *key = toCString(addr[i]);
      char *value = toCString(addr[i + 1]);
      idx += snprintf(string + idx, sizeof(string) - idx, "%s: %s", key, value);
      free(key);
      free(value);
    }
    if (len == 1) idx += snprintf(string + idx, sizeof(string) - idx, ",");

    idx += snprintf(string + idx, sizeof(string) - idx, "}");
  }
  else if ((addr[0] & STRING_MD_MASK) == STRING_MD) {
    int len = (int)addr[1]/2;
    idx += snprintf(string + idx, sizeof(string) - idx, "%s", "~");
    for (int i = 2; i < len + 2; i++) {
      char *ch = toCString(addr[i]);
      idx += snprintf(string + idx, sizeof(string) - idx, "%s", ch);
      free(ch);
    }
    idx += snprintf(string + idx, sizeof(string) - idx, "%s", "~");
  }

  else if (((addr[0] & DICT_MD_MASK) == APPEND_MD)) {
    int len = (int)addr[1];

    for (int i = 2; i <= len + 1; i = i + 2) {
      if (i > 2) idx += snprintf(string + idx, sizeof(string) - idx, ", ");
      if (append_block(addr[i]) == BOOL_TRUE) {
        char *append_dict = toCString(addr[i]);
        idx += snprintf(string + idx, sizeof(string) - idx, "%s", append_dict);
        free(append_dict);
        break;
      }
      char *key = toCString(addr[i]);
      char *value = toCString(addr[i + 1]);
      idx += snprintf(string + idx, sizeof(string) - idx, "%s: %s", key, value);
      free(key);
      free(value);
    }
    if (len == 1) idx += snprintf(string + idx, sizeof(string) - idx, ",");
  }
  else {
    idx += snprintf(string + idx, sizeof(string) - idx, "Unknown heap value: %#018lx", *addr);
  }

  if (idx < sizeof(string) - 2) {
    string[idx] = '\0';
  }
  char *buffer = malloc(idx + 1);
  if (buffer != NULL) {
    strcpy(buffer, string);
  }
  return buffer;
}

void printHelp(FILE *out, SNAKEVAL val) {
  char* string = toCString(val);
  fprintf(out, "%s", string);
  free(string);
}


/*
Converts the SNAKEVAL to a SNAKE-string. First converts the given SNAKEVAL to a C-string,
then creates a SNAKE-string of the string metadata block, length of the string, and the
string contents itself (made of tagged SNAKE characters).
*/
SNAKEVAL toSnakeString(SNAKEVAL val) {  
  // if the val is already a SNAKE-string, return it
  if (untagString(val) != NIL) {
    return val;
  }
  char* raw_string = toCString(val);
  int length = strlen(raw_string);
  SNAKEVAL* snake_string = malloc(sizeof(SNAKEVAL) * (2 + length));
  if (!snake_string) { error(ERR_OUT_OF_MEMORY, val); }

  snake_string[0] = STRING_MD;
  snake_string[1] = length * 2;
  for (int i = 0; i < length; i++) {
    snake_string[i + 2] = (raw_string[i] << 4) | CHAR_TAG;
  }
  free(raw_string);
  return (uint64_t)snake_string | HEAP_TAG;
}


/*
Tries to convert a SNAKE-string to a SNAKE-int.
Raises ERR_TO_INT if given a non-string or a non-numeric string.
*/
SNAKEVAL toSnakeInt(SNAKEVAL val) {
  // check that operand is a string
  SNAKEVAL *addr = untagString(val);
  if (addr != NIL) {

    char* endptr;
    int len = (int) addr[1]/2;
    char* str = malloc(len + 1);
    int idx = 0;
    
    for (int i = 0; i < len; i++) {
      SNAKEVAL tagged_char = addr[i + 2];
      if ((tagged_char & CHAR_TAG_MASK) != CHAR_TAG) {
        free(str);
        error(ERR_TO_INT, val);
      }
      str[i] = (char)(tagged_char >> 4);
    }
    int64_t i = strtoll(str, &endptr, 10);

    // check for conversion errors: no digits found or leftover junk
    if (!(endptr == str || *endptr != '\0')) {
      free(str);
      return ((SNAKEVAL)i * 2); // SNAKEVAL-tagged int
    }
    free(str);
  }
  error(ERR_TO_INT, val);
}


SNAKEVAL printStack(SNAKEVAL val, uint64_t* rsp, uint64_t* rbp, uint64_t args) {
  printf("RSP: %#018llx\t==>  ", (uint64_t)rsp); fflush(stdout);
  printHelp(stdout, *rsp); fflush(stdout);
  printf("\nRBP: %#018llx\t==>  ", (uint64_t)rbp); fflush(stdout);
  printHelp(stdout, *rbp); fflush(stdout);
  printf("\n(difference: %llu)\n", (uint64_t)(rsp - rbp)); fflush(stdout);
  printHelp(stdout, *rbp); fflush(stdout);
  printf("\n(difference w. stack_bottom: %llu)\n", (uint64_t)(rsp - STACK_BOTTOM)); fflush(stdout);
  // printf("Requested return val: %#018lx\t==> ", (uint64_t)val); fflush(stdout);
  // printHelp(stdout, val); fflush(stdout);
  // printf("\n"); fflush(stdout);
  // printf("Num args: %ld\n", args);

  uint64_t* origRsp = rsp;
  
  if (rsp > rbp) {
    printf("Error: RSP and RBP are not properly oriented\n"); fflush(stdout);
  } else {
    for (uint64_t* cur = rsp; cur < STACK_BOTTOM + 3; cur++) {
      if (cur == STACK_BOTTOM) {
        printf("BOT %#018llx: %#018llx\t==>  old rbp\n", (uint64_t)cur, *cur); fflush(stdout);
      } else if (cur == rbp) {
        printf("RBP %#018llx: %#018llx\t==>  old rbp\n", (uint64_t)cur, *cur); fflush(stdout);
      } else if (cur == origRsp) {
        printf("    %#018llx: %#018llx\t==>  old rbp\n", (uint64_t)cur, *cur); fflush(stdout);
      } else if (cur == rbp + 1) {
        printf("    %#018llx: %#018llx\t==>  saved ret\n", (uint64_t)cur, *cur); fflush(stdout);
        rsp = rbp + 2;
        rbp = (uint64_t*)(*rbp);
      } else if (cur == STACK_BOTTOM + 2) {
        printf("    %#018llx: %#018llx\t==>  heap\n", (uint64_t)cur, *cur); fflush(stdout);
      } else {
        printf("    %#018llx: %#018llx\t==>  ", (uint64_t)cur, *cur); fflush(stdout);
        printHelp(stdout, *cur); fflush(stdout);
        printf("\n"); fflush(stdout);
      }
    }
  }
  return val;
}


/*
Allocates a new SNAKE-string for the result of concatenating str2 onto str1.
Raises ERR_CONCAT_NOT_STR if either operand is not a SNAKE-string.
*/
SNAKEVAL concatString(SNAKEVAL val1, SNAKEVAL val2) {
  SNAKEVAL* str1 = untagString(val1);
  SNAKEVAL* str2 = untagString(val2);

  if (str1 == NIL) {
    error(ERR_CONCAT_NOT_STR, val1);
  }
  if (str2 == NIL) {
    error(ERR_CONCAT_NOT_STR, val2);
  }

  int len1 = str1[1] / 2;
  int len2 = str2[1] / 2;
  int result_len = len1 + len2;

  SNAKEVAL *result = malloc(sizeof(SNAKEVAL) * (result_len + 3));
  if (!result) { error(ERR_OUT_OF_MEMORY, val1); }

  result[0] = STRING_MD;
  result[1] = result_len * 2;

  for (int i = 0; i < len1; i++) {
    result[i + 2] = (SNAKEVAL) str1[i + 2];
  }
  for (int j = 0; j < len2; j++) {
    result[j + len1 + 2] = (SNAKEVAL) str2[j + 2];
  }
  result[result_len + 2] = '\0';

  return (uint64_t)result | HEAP_TAG;
}


SNAKEVAL getDictKeys(SNAKEVAL val) {
  if (((val & HEAP_TAG_MASK) == HEAP_TAG)) {
    uint64_t* addr = (uint64_t*)(val & ~0x7ULL);
    if ((addr[0] & DICT_MD_MASK) == DICT_MD) {
      int num_entries = addr[1] / 2;
      SNAKEVAL *all_keys = malloc(sizeof(SNAKEVAL) * (num_entries + 2));
      if (!all_keys) { error(ERR_OUT_OF_MEMORY, val); }
      all_keys[0] = TUPLE_MD;
      all_keys[1] = addr[1];

      for (int i = 0; i < num_entries; i++) {
        int dict_idx = (2 * i) + 2;
        int tuple_idx = i + 2;
        if ((append_block(addr[dict_idx])) == BOOL_TRUE) {
          SNAKEVAL more_keys = getDictKeys(addr[dict_idx]); 
          uint64_t* more_keys_addr = (uint64_t*)(more_keys & ~0x7ULL);
          int j = 2;
          while (i < num_entries) { 
            SNAKEVAL new_key = more_keys_addr[j];
            all_keys[tuple_idx] = new_key;
            tuple_idx++; 
            i++;
            j++;
          }
          break;
        }
        else {
          SNAKEVAL key_ptr = addr[dict_idx];
          all_keys[tuple_idx] = key_ptr;
        }
      }
      return (uint64_t)all_keys | HEAP_TAG;
    }

    if ((addr[0] & APPEND_MD_MASK) == APPEND_MD) {
      int num_entries = addr[1] / 2;
      SNAKEVAL *all_keys = malloc(sizeof(SNAKEVAL) * (num_entries));
      if (!all_keys) { error(ERR_OUT_OF_MEMORY, val); }
      all_keys[0] = TUPLE_MD;
      all_keys[1] = addr[1];

      for (int i = 0; i < num_entries; i++) {
        int dict_idx = (2 * i) + 2;
        int tuple_idx = i + 2;
        if ((append_block(addr[dict_idx])) == BOOL_TRUE) {
          SNAKEVAL more_keys = getDictKeys(addr[dict_idx]);
          uint64_t* more_keys_addr = (uint64_t*)(more_keys & ~0x7ULL);
          int j = 2;
          while (i < num_entries) {
            all_keys[tuple_idx] = more_keys_addr[j];
            tuple_idx++; 
            i++;
            j = j + 2;
          } 
          break;
        }
        else {
          SNAKEVAL key_ptr = addr[dict_idx];
          all_keys[tuple_idx] = key_ptr;
        }
      }
      uint64_t tagged_all_keys = (uint64_t)all_keys | HEAP_TAG;
      return tagged_all_keys;
    }
  }
  error(ERR_NOT_DICT, val);
}

SNAKEVAL input() {
  char *text = NULL;
  size_t min_size = 4;
  getline(&text, &min_size, stdin);

  if (strcmp(text, "true") == 0) {
    free(text);
    return BOOL_TRUE;
  }
  else if (strcmp(text, "false") == 0) {
    free(text);
    return BOOL_FALSE;
  }
  else if (strcmp(text, "0") == 0) {
    free(text);
    return 0x0;
  }
  else {
    char *endptr;
    errno = 0;
    int64_t num = strtoll(text, &endptr, 10);

    if (errno == ERANGE || num >= 4611686018427387904 || num <= -4611686018427387905) {
      fprintf(stderr, "Integer overflow: can't use ints that are >=2^62 or <=(-2^62 - 1)\n");
      free(text);
      free(HEAP);
      exit(1);
    } 
    else if (endptr == text) {
      fprintf(stderr, "Must enter 'true', 'false', or an integer\n");
      free(text);
      free(HEAP);
      exit(1);
    } 
    else {
      free(text);
      return num << 1;
    }
  }
}

SNAKEVAL print(SNAKEVAL val) {
  printHelp(stdout, val);
  printf("\n");
  fflush(stdout);
  return val;
}

void error(uint64_t code, SNAKEVAL val) {
  switch (code) {
  case ERR_COMP_NOT_NUM:
    fprintf(stderr, "Error: comparison expected a number, got "); printHelp(stderr, val);
    break;
  case ERR_ARITH_NOT_NUM:
    fprintf(stderr, "Error: arithmetic expected a number, got "); printHelp(stderr, val);
    break;
  case ERR_LOGIC_NOT_BOOL:
    fprintf(stderr, "Error: logic expected a boolean, got "); printHelp(stderr, val);
    break;
  case ERR_IF_NOT_BOOL:
    fprintf(stderr, "Error: if expected a boolean, got "); printHelp(stderr, val);
    break;
  case ERR_OVERFLOW:
    fprintf(stderr, "Error: Integer overflow, got "); printHelp(stderr, val);
    break;
  case ERR_GET_NOT_HEAP_ITEM:
    fprintf(stderr, "Error: get expected either a tuple, dict, or string, got "); printHelp(stderr, val);
    break;
  case ERR_GET_LOW_INDEX:
    fprintf(stderr, "Error: index too small to get, got "); printHelp(stderr, val);
    break;
  case ERR_GET_HIGH_INDEX:
    fprintf(stderr, "Error: index too large to get, got "); printHelp(stderr, val);
    break;
  case ERR_NIL_DEREF:
    fprintf(stderr, "Error: tried to access component of nil\n");
    break;
  case ERR_OUT_OF_MEMORY:
    fprintf(stderr, "Error: out of memory, wanted to make tuple: "); printHelp(stderr, val);
    break;
  case ERR_SET_NOT_HEAP_ITEM:
    fprintf(stderr, "Error: set expected a tuple or a dict, got "); printHelp(stderr, val);
    break;
  case ERR_SET_LOW_INDEX:
    fprintf(stderr, "Error: index too small to set, got "); printHelp(stderr, val);
    break;
  case ERR_SET_HIGH_INDEX:
    fprintf(stderr, "Error: index too large to set, got "); printHelp(stderr, val);
    break;
  case ERR_CALL_NOT_CLOSURE:
    fprintf(stderr, "Error: tried to call a non-closure value: "); printHelp(stderr, val);
    break;
  case ERR_CALL_ARITY_ERR:
    fprintf(stderr, "Error: arity mismatch in call, got "); printHelp(stderr, val);
    break;
  case ERR_INDEX_NOT_NUM: 
    fprintf(stderr, "Error: expected numeric index, got "); printHelp(stderr, val);
    break;
  case ERR_UNPACK_TUPLE: 
    fprintf(stderr, "Error: number of values to unpack does not match size of tuple: "); printHelp(stderr, val);
    break;
  case ERR_STR_NOT_CHAR: // when interpolating ids into string
    fprintf(stderr, "Error: string must be made of characters. Got invalid character with value: "); printHelp(stderr, val);
    break;
  case ERR_KEY_NOT_STR:
    fprintf(stderr, "Error: dictionary keys must be strings, got key "); printHelp(stderr, val);
    break;
  case ERR_KEY_MISSING:
    fprintf(stderr, "Error: key missing in dictionary, got key: "); printHelp(stderr, val);
    break;
  case ERR_STR_TO_INT:
    fprintf(stderr, "Error: cannot create an integer of string "); printHelp(stderr, val);
    break;
  case ERR_FIND_NOT_DICT:
    fprintf(stderr, "Error: cannot use keys to access non-dictionary "); printHelp(stderr, val);
    break;
  case ERR_NOT_HEAP_ITEM:
    fprintf(stderr, "Error: expected a heap item (list, string, dict). Got: "); printHelp(stderr, val);
    break;
  case ERR_SUB_FORMAT_STR:
    fprintf(stderr, "Error: a format string cannot contain a format string. Got: "); printHelp(stderr, val);
    break;
  case ERR_DICT_GET_NOT_STR:
    fprintf(stderr, "Error: index for accessing a dictionary value not a string. Got: "); printHelp(stderr, val);
    break;
  case ERR_TO_INT:
    fprintf(stderr, "Error: toInt expected numeric string, got "); printHelp(stderr, val);
    break;
  case ERR_CONCAT_NOT_STR:
    fprintf(stderr, "Error: cannot concatenate non-string "); printHelp(stderr, val);
    break;
  case ERR_NOT_DICT:
    fprintf(stderr, "Error: expected a dictionary, got "); printHelp(stderr, val);
    break;
  case ERR_KEY_EXISTS:
    fprintf(stderr, "Error: dictionary contains duplicate keys of value: "); printHelp(stderr, val);
    break;
  default:
    fprintf(stderr, "Error: Unknown error code: %lu, val: ", code); printHelp(stderr, val);
  }
  fprintf(stderr, "\n");
  fflush(stderr);
  fflush(stdout);
  free(HEAP);
  exit(code);
}


/*
  Try to reserve the desired number of bytes of memory, and free garbage if
  needed.  Fail (and exit the program) if there is insufficient memory.  Does 
  not actually allocate the desired number of bytes of memory; the caller 
  will do that.

  Arguments:

    uint64_t* alloc_ptr - the current top of the heap (which we store in R15), where
                          the next allocation should occur, if possible
    uint64_t bytes_needed - the number of bytes of memory we want to allocate
                            (including padding)
    uint64_t* cur_frame - the base pointer of the topmost stack frame of our code
                          (i.e., RBP)
    uint64_t* cur_stack_top - the stack pointer of the topmost stack frame of our
                              code (i.e., RSP)

  Returns:
    The new top of the heap (i.e. the new value of R15) after garbage collection.  
    Does not actually allocate bytes_needed space.

  Side effect:
    Also updates HEAP and HEAP_END to point to the new location of the heap
*/
uint64_t* try_gc(uint64_t* alloc_ptr, uint64_t bytes_needed, uint64_t* cur_frame, uint64_t* cur_stack_top) {
  // printf("printing stack before gc");
  // printStack(0, cur_stack_top, STACK_BOTTOM, 0);
  uint64_t* new_heap = (uint64_t*)calloc(HEAP_SIZE + 15, sizeof(uint64_t));
  uint64_t* old_heap = HEAP;
  uint64_t* old_heap_end = HEAP_END;

  uint64_t* new_r15 = (uint64_t*)(((uint64_t)new_heap + 15) & ~0xF);
  uint64_t* new_heap_end = new_r15 + HEAP_SIZE;

  // printf("printing old heap!!");
  // naive_print_heap(old_heap, old_heap_end);
  FROM_S = (uint64_t*)(((uint64_t)HEAP + 15) & ~0xF);
  FROM_E = HEAP_END;
  TO_S = new_r15;
  TO_E = new_heap_end;

  // Abort early, if we can't allocate a new to-space
  if (new_heap == NULL) {
    fprintf(stderr, "Out of memory: could not allocate a new semispace for garbage collection\n");
    fflush(stderr);
    if (old_heap != NULL) free(old_heap);
    exit(ERR_OUT_OF_MEMORY);
  }
  
  new_r15 = gc(STACK_BOTTOM, cur_frame, cur_stack_top, FROM_S, HEAP_END, new_r15);
  HEAP = new_heap;
  HEAP_END = new_heap_end;
  free(old_heap);

  // Note: strict greater-than is correct here: if new_r15 + (bytes_needed / 8) == HEAP_END,
  // that does not mean we're *using* the byte at HEAP_END, but rather that it would be the
  // next free byte, which is still ok and not a heap-overflow.
  if (bytes_needed / sizeof(uint64_t) > HEAP_SIZE) {
    fprintf(stderr, "Allocation error: needed %llu words, but the heap is only %ld words\n",
            bytes_needed / sizeof(uint64_t), HEAP_SIZE);
    fflush(stderr);
    if (new_heap != NULL) free(new_heap);
    exit(ERR_OUT_OF_MEMORY);
  } else if((new_r15 + (bytes_needed / sizeof(uint64_t))) > HEAP_END) {
    fprintf(stderr, "Out of memory: needed %llu words, but only %ld remain after collection\n",
            bytes_needed / sizeof(uint64_t), (HEAP_END - new_r15));
    fflush(stderr);
    if (new_heap != NULL) free(new_heap);
    exit(ERR_OUT_OF_MEMORY);
  } else {
    // printf("printing stack after gc");
    // printStack(0, cur_stack_top, STACK_BOTTOM, 0);
    // naive_print_heap(HEAP, HEAP);
    // printf("\n");
    return new_r15;
  }
  // printf("printing stack after gc");
  // printStack(0, cur_stack_top, STACK_BOTTOM, 0);
  // naive_print_heap(HEAP, HEAP);
  // printf("\n");
  return new_r15;
}

int main(int argc, char** argv) {
  HEAP_SIZE = 100000;
  if (argc > 1) { HEAP_SIZE = atoi(argv[1]); }
  if (HEAP_SIZE < 0 || HEAP_SIZE > 1000000) { HEAP_SIZE = 0; }
  HEAP = (uint64_t*)calloc(HEAP_SIZE + 15, sizeof(uint64_t));

  uint64_t* aligned = (uint64_t*)(((uint64_t)HEAP + 15) & ~0xF);
  HEAP_END = aligned + HEAP_SIZE;
  /* printf("HEAP = %p, aligned = %p, HEAP_END = %p\n", HEAP, aligned, HEAP_END); */
  SNAKEVAL result = our_code_starts_here(aligned, (int)HEAP_SIZE);
  // smarter_print_heap(aligned, HEAP_END, TO_S, TO_E); 
  // naive_print_heap(HEAP, HEAP);
  print(result);

  free(HEAP);
  return 0;
}
