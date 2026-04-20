#include <stdint.h>
#include <stdbool.h>
#include <string.h>
#include <stdlib.h>
#include <stdio.h>

/*
|| PROGRAM HELPERS 
*/

//print line, for compactness when debugging
#define pr(s) printf("%s", s)

#define WHITESPACE " \n\r\t\v\f"
#define NUMBERS "1234567890"
#define PUNCTUATORS ":;({[]}),.!"
#define OPERATORS PUNCTUATORS "@#$%^&*-=+/"

bool contains(const char *a, const char b) {
	size_t s = strlen(a);
	for (size_t i=0; i<s; i++) {
		if (a[i] == b) return true;
	}
	return false;
}

char *loadf(const char *path) {
	FILE *fpntr = fopen(path, "rb");
	if (!fpntr) return NULL;

	fseek(fpntr, 0, SEEK_END);
	size_t fsize = ftell(fpntr);
	rewind(fpntr);

	char *file = (char *)calloc(sizeof(char), fsize+1);
	if (!file) return NULL;

	fread(file, sizeof(char), fsize, fpntr);

	fclose(fpntr);
	return file;
}

void *safe_realloc(void *mem, size_t size) {
	void *tmp = realloc(mem, size);
	if (!tmp) {
		printf("memory error");
		exit(1);
	}
	return tmp;
}

void *safe_malloc(size_t size) {
	void *tmp = malloc(size);
	if (!tmp) {
		printf("memory error");
		exit(1);
	}
	return tmp;
}

/*
|| PROGRAM PROCESSING
*/

typedef struct AST_node {
	char *beg;
	char *end;

	struct AST_node **children;
	int64_t childC;

	enum {
		none,
		addsub,
		muldiv,
	} priority;
	
	enum {
		//Lexer defined types
		org,
		add,
		sub,
		mul,
		div__,
		idn,
		bop,
		bcl,
		eof,
	} type;

	int used;

} AST_node;

void acperror(const char *msg) {
	printf("%s\n", msg);
}

int lexer_next(AST_node *n, const char *endptr) {

	if (n->end == endptr) {
		n->type = eof;
		return 0;
	}

	while (contains(WHITESPACE, *n->end)) {
		n->end++;
		if (n->end == endptr) {
			n->type = eof;
			return 0;
		}
	}
	n->beg = n->end;

	if (contains(PUNCTUATORS, *n->beg)) {
		n->end++;
		goto eval;
	}

	if (contains(NUMBERS, *n->end)) {
		while (!contains(WHITESPACE, *n->end) && !contains(OPERATORS, *n->end) && n->end != endptr) n->end++;
		goto eval;
	}

	bool isSep = contains(OPERATORS, *n->beg);
	while (
		n->end < endptr &&
		isSep == contains(OPERATORS, *n->end) &&
		!contains(WHITESPACE, *n->end) &&
		!contains(PUNCTUATORS, *n->end)
	) n->end++;

eval:;

	if (!strncmp("+", n->beg, n->end-n->beg)) { n->priority = addsub; n->type = add; }
	else if (!strncmp("-", n->beg, n->end-n->beg)) { n->priority = addsub; n->type = sub; }
	else if (!strncmp("*", n->beg, n->end-n->beg)) { n->priority = muldiv; n->type = mul; }
	else if (!strncmp("/", n->beg, n->end-n->beg)) { n->priority = muldiv; n->type = div__; }
	else if (!strncmp("(", n->beg, n->end-n->beg)) n->type = bop;
	else if (!strncmp(")", n->beg, n->end-n->beg)) n->type = bcl;
	else n->type = idn;

	return 1;
}

/*
|| PROGRAM PARSER
*/

size_t getMaxPrio(AST_node *nodes, size_t nodeC) {
	size_t p = 0;
	size_t m = 0;
	for (size_t i=0; i<nodeC; i++) {
		nodes[i].priority += m;
		if (nodes[i].priority > p) p = nodes[i].priority;
		if (nodes[i].type == bop) m += 2;
		if (nodes[i].type == bcl) m -= 2;
	}
	return p;
}

void free_children(AST_node *n) {
	n->childC = 0;
	free(n->children);
}

void add_node_child(AST_node *n, AST_node *s) {
	n->childC++;
	n->children = safe_realloc(n->children, n->childC * sizeof(AST_node *));
	n->children[n->childC - 1] = s;
}

void remove_node_child(AST_node *n) {
	//No need to realloc the memory buffer, as it will automatically overwrite the old child when adding the next child.
	n->childC--;
}

AST_node *get_last_child(AST_node *n) {
	return n->children[n->childC-1];
}

int requireLeftRight(size_t i, size_t max) {
	if (i==0 || i==max-1) return 1;
	return 0;
}

int validate(AST_node *node) {
	if (node->type == idn) return 1;
	if (node->type == bop || node->type == bcl) return 0;
	acperror("invalid value");
	return 0;
}

AST_node *parse(AST_node *nodes, size_t nodeC) {
	AST_node root = {0};
	AST_node sstack = {0};
	add_node_child(&sstack, &root);

	size_t max_prio = getMaxPrio(nodes, nodeC);
	for (size_t prio = max_prio; prio != 0; prio--)
	for (size_t i=0; i<nodeC; i++) {
		AST_node *stack_top = get_last_child(&sstack);

		switch (nodes[i].type) {
		//Higher priority nodes must consume their braces
		case add: case mul: case sub: case div__:
			if (nodes[i].priority != prio) continue;
			if (requireLeftRight(i, nodeC)) { acperror("expected value"); continue; }

			add_node_child(stack_top, &nodes[i]);
			add_node_child(&sstack, &nodes[i]);
			stack_top = get_last_child(&sstack);

			if (nodes[i-1].used == false && validate(&nodes[i-1])) { add_node_child(stack_top, &nodes[i-1]); nodes[i-1].used = true; }
			if (nodes[i+1].used == false && validate(&nodes[i+1])) { add_node_child(stack_top, &nodes[i+1]); nodes[i+1].used = true; }
			break;

		case idn:
			if (requireLeftRight(i, nodeC)) continue;
			if (nodes[i-1].type == idn || nodes[i+1].type == idn) acperror("expected a ';'");
			break;

		case bop: case bcl: break;
		
		default: acperror("unexpected token, proceding.");
		}
	}

	AST_node *out = safe_malloc(sizeof(AST_node));
	*out = root;
	return out;
}

/*
|| PROGRAM EXECUTION
*/

int64_t retrieve_val(AST_node *n) {
	char str[n->end - n->beg + 1];
	str[n->end - n->beg] = 0;
	strncpy(str, n->beg, n->end - n->beg);
	
	char *endptr;
	int64_t x = strtoll(str, &endptr, 0);
	if (*endptr != '\0') acperror("invalid value, proceding");
	return x;
}

void eval_expression(AST_node *n, int64_t *val, size_t depth){
	switch (n->type) {
	case mul:
		for (int64_t i=0; i<n->childC; i++) {
			if (n->children[i]->type != idn) eval_expression(n->children[i], val, depth + 1);
			else {
				int64_t v = retrieve_val(n->children[i]);
				if (depth == 0 && i == 0) *val = v;
				else *val *= v;
			}
		}
		break;

	case div__:
		for (int64_t i=0; i<n->childC; i++) {
			if (n->children[i]->type != idn) eval_expression(n->children[i], val, depth + 1);
			else {
				int64_t v = retrieve_val(n->children[i]);
				if (depth == 0 && i == 0) *val = v;
				else *val /= v;
			}
		}
		break;

	case sub:
		for (int64_t i=0; i<n->childC; i++) {
			if (n->children[i]->type != idn) eval_expression(n->children[i], val, depth + 1);
			else {
				int64_t v = retrieve_val(n->children[i]);
				if (depth == 0 && i == 0) *val = v;
				else *val -= v;
			}
		}
		break;
	
	case add:
		for (int64_t i=0; i<n->childC; i++) {
			if (n->children[i]->type != idn) eval_expression(n->children[i], val, depth + 1);
			else *val += retrieve_val(n->children[i]);
		}
		break;
	
	default: acperror("unexpected token, proceding");
	}
}

/*
|| PROGRAM WRAPPER
*/

void visualize_branch(AST_node *n, size_t nesting) {
	for (size_t i=0; i<nesting; i++) putchar('\t');

	printf("%d: [", n->type);
		fwrite(n->beg, sizeof(char), n->end - n->beg, stdout);
	printf("]\n");

	for (int64_t i=0; i<n->childC; i++) {
		visualize_branch(n->children[i], nesting + 1);
	}
}

void funcAC(char *file) {
	const char *endptr = strrchr(file, '\0');

	size_t nodeC = 0;
	//ty claude (forgor to initialize memory)
	AST_node *nodes = calloc(sizeof(AST_node), 1);

	{
		AST_node n = nodes[0];
		n.beg = file;
		n.end = n.beg;

		while (lexer_next(&n, endptr)) {
			nodeC++;
			nodes = safe_realloc(nodes, nodeC * sizeof(AST_node));
			nodes[nodeC-1] = n;
		};
	}
	AST_node *root = parse(nodes, nodeC);

	int64_t x = 0;
	eval_expression(root->children[0], &x, 0);
	printf("%lld\n", x);
	
	free(root);
	for (size_t i=0; i<nodeC; i++) free_children(&nodes[i]);
}

/*
|| PROGRAM TEST
*/

int main(int argc, char *argv[]) {
	if (argc == 2) funcAC(argv[1]);
	else printf("Usage: calc \"<expression>\".\nExpressions may contain '+', '-', '*', '/', '(' and ')'.");
}
