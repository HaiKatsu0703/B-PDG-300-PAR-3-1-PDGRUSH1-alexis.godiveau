##
## EPITECH PROJECT, 2022
## Rush_1
## File description:
## Makefile
##

SRC =	pushswap.hs	\

OBJS =	*.hi \
		*.o

CC = ghc

NAME = pushswap_checker

all:	
	${CC} ${SRC} -o ${NAME}

clean:
	${RM} ${OBJS}

fclean:	clean
	${RM} ${NAME}

re:	fclean all

.PHONY: all clean fclean re