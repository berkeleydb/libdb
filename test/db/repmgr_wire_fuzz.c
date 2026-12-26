/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * repmgr_wire_fuzz --
 *	Malformed Replication Manager messages from an unauthenticated TCP
 *	client must not crash, corrupt or stop the site that receives them.
 *
 *	The Replication Manager listens on a TCP port as soon as an application
 *	calls DB_ENV->repmgr_start().  Without TLS, anyone who can connect to
 *	that port can send it bytes.  Each case below is one short byte
 *	sequence that used to make the receiving site read or write outside a
 *	buffer, dereference an uninitialised pointer, or panic its
 *	environment.  A site that survives a case still answers afterwards:
 *	the test checks that with a well-formed version proposal after every
 *	case, and at the end by writing through the site's own database handle.
 *
 *	The site runs in a child process so that a crash is reported as that
 *	case's failure.  Build the library with AddressSanitizer to see the
 *	out-of-bounds accesses that do not happen to fault.  The site's
 *	message callback reads every byte it is handed, so a segment that
 *	lies outside its message faults there.
 *
 * usage: repmgr_wire_fuzz <home> <port> [case-number]
 * Exit 0 = PASS.
 */
#include <sys/types.h>
#include <sys/socket.h>
#include <sys/wait.h>

#include <arpa/inet.h>
#include <netinet/in.h>

#include <errno.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include "db.h"

/* Wire constants, from src/dbinc/repmgr.h. */
#define	T_PERMLSN	1
#define	T_HANDSHAKE	2
#define	T_REP_MESSAGE	3
#define	T_HEARTBEAT	4
#define	T_APP_MESSAGE	5
#define	T_APP_RESPONSE	6
#define	T_RESP_ERROR	7
#define	T_OWN_MSG	8

#define	OWN_CONNECT_REJECT	1
#define	OWN_JOIN_REQUEST	4
#define	OWN_PARM_REFRESH	6
#define	OWN_REMOVE_REQUEST	8
#define	OWN_SHARING		11

#define	APP_CHANNEL_CONNECTION	0x02

static u_int8_t msg[4096];
static size_t msglen;

/*
 * How to deliver the case: if split is not 0, send msg[0..split), wait for
 * the site's answer, then send the rest; if reset is set, close with a TCP
 * reset as soon as the last byte is sent.
 */
static size_t split;
static int reset;

#ifndef MSG_NOSIGNAL
#define	MSG_NOSIGNAL	0		/* The test ignores SIGPIPE instead. */
#endif

static void
put8(u_int8_t v)
{
	msg[msglen++] = v;
}

static void
put32(u_int32_t v)
{
	v = htonl(v);
	memcpy(msg + msglen, &v, 4);
	msglen += 4;
}

static void
putn(const void *p, size_t n)
{
	memcpy(msg + msglen, p, n);
	msglen += n;
}

/* The 9-byte header every repmgr message starts with. */
static void
hdr(u_int8_t type, u_int32_t w1, u_int32_t w2)
{
	put8(type);
	put32(w1);
	put32(w2);
}

/*
 * A version-1 handshake that carries a version proposal after the host
 * name, as a current site sends first.  The control part is the sender's
 * DB_REPMGR_V1_HANDSHAKE struct as it sits in memory (version in host byte
 * order, port and priority in network order, 12 bytes with padding); the
 * rec part is "host\0", the marshalled min and max, and one more NUL.
 */
static void
version_proposal(void)
{
	static const char host[] = "127.0.0.1";
	struct {
		u_int32_t version;
		u_int16_t port;
		u_int32_t priority;
	} v1;

	memset(&v1, 0, sizeof(v1));
	v1.version = 1;
	v1.port = htons(5000);
	v1.priority = htonl(100);
	hdr(T_HANDSHAKE, (u_int32_t)sizeof(v1), (u_int32_t)sizeof(host) + 9);
	putn(&v1, sizeof(v1));
	putn(host, sizeof(host));
	put32(1);		/* min */
	put32(4);		/* max */
	put8(0);
}

/* A version-4 handshake for an application channel from an unknown host. */
static void
app_channel_handshake(void)
{
	static const char host[] = "198.51.100.7";

	hdr(T_HANDSHAKE, 12, (u_int32_t)sizeof(host));
	put8(0x13); put8(0x89);			/* port */
	put8(0); put8(0);			/* alignment */
	put32(0);				/* ack policy */
	put32(APP_CHANNEL_CONNECTION);		/* flags */
	putn(host, sizeof(host));
}

struct wcase {
	const char *name;
	void (*build)(void);
};

/* RESP_ERROR as the first message indexes a NULL response table. */
static void
c_resp_error(void)
{
	hdr(T_RESP_ERROR, 7, 0x00100000);
}

/* A segment count that wraps the 32-bit allocation size. */
static void
c_app_msg_wrap(void)
{
	hdr(T_APP_MESSAGE, 0, 107374180);
}

/* An OWN_MSG of a type that no site sends. */
static void
c_own_unknown(void)
{
	version_proposal();
	hdr(T_OWN_MSG, 4, 99);
	put32(0);
}

/* JOIN and REMOVE requests too short to hold a site. */
static void
c_join_short(void)
{
	version_proposal();
	hdr(T_OWN_MSG, 4, OWN_JOIN_REQUEST);
	put32(0);
}

static void
c_remove_short(void)
{
	version_proposal();
	hdr(T_OWN_MSG, 4, OWN_REMOVE_REQUEST);
	put32(0);
}

/* A site whose host name has length zero. */
static void
c_join_nohost(void)
{
	version_proposal();
	hdr(T_OWN_MSG, 10, OWN_JOIN_REQUEST);
	put32(0);		/* host.size */
	put8(0x13); put8(0x88);	/* port */
	put32(0);		/* flags */
}

/*
 * A host name longer than any real one.  The site keeps a member's name in
 * buffers sized for MAXHOSTNAMELEN and does not check that it fits.
 */
static void
c_join_longhost(void)
{
	static u_int8_t host[1000];

	memset(host, 'h', sizeof(host) - 1);
	version_proposal();
	hdr(T_OWN_MSG, 10 + (u_int32_t)sizeof(host), OWN_JOIN_REQUEST);
	put32((u_int32_t)sizeof(host));
	putn(host, sizeof(host));
	put8(0x13); put8(0x88);	/* port */
	put32(0);		/* flags */
}

/* A membership list from a stranger, too short to parse. */
static void
c_sharing_short(void)
{
	version_proposal();
	hdr(T_OWN_MSG, 4, OWN_SHARING);
	put32(0);
}

/* A membership list whose first site cannot be unmarshalled. */
static void
c_sharing_badsite(void)
{
	version_proposal();
	hdr(T_OWN_MSG, 12, OWN_SHARING);
	put32(0xffffffff);	/* version */
	put32(0xffffffff);	/* gen */
	put32(0x7fffffff);	/* host.size, far past the body */
}

/* A handshake with an empty rec part once parameters are due. */
static void
c_handshake_norec(void)
{
	version_proposal();
	hdr(T_HANDSHAKE, 12, 0);
	put32(0); put32(0); put32(0);
}

/* PARM_REFRESH on an application channel, which has no site. */
static void
c_app_parm_refresh(void)
{
	version_proposal();
	app_channel_handshake();
	hdr(T_OWN_MSG, 8, OWN_PARM_REFRESH);
	put32(0x41414141);
	put32(0x41414141);
}

/*
 * RESP_ERROR on an application channel that this site never sent a request
 * on: there is no table of pending requests for the tag to index.
 */
static void
c_app_resp_error(void)
{
	version_proposal();
	app_channel_handshake();
	hdr(T_RESP_ERROR, 7, 0x00100000);
}

/* A replication message on an application channel. */
static void
c_app_rep_message(void)
{
	version_proposal();
	app_channel_handshake();
	hdr(T_REP_MESSAGE, 4, 0);
	put32(0);
}

/* An application message shorter than its own metadata. */
static void
c_app_msg_short(void)
{
	version_proposal();
	app_channel_handshake();
	hdr(T_APP_MESSAGE, 4, 1);
	put32(0);
}

/*
 * One segment whose offset is far outside the buffer.  The body
 * is the index (end marker, length, offset) and then the 12-byte metadata.
 */
static void
c_app_msg_offset(void)
{
	version_proposal();
	app_channel_handshake();
	hdr(T_APP_MESSAGE, 24, 1);
	put32(0xffffffff);	/* end marker */
	put32(64);		/* length */
	put32(0x40000000);	/* offset */
	put32(0); put32(0); put32(0);
}

/*
 * A message of nearly 4 GB.  Summed in 32 bits, the size of its buffer
 * wraps to a few bytes, and the body that follows is read past the end of
 * it.  Summed correctly, the buffer cannot be allocated (the site's malloc
 * refuses a request that large), and the site must drop the connection
 * rather than stop.
 */
static void
c_app_msg_huge(void)
{
	static const u_int8_t body[512];

	version_proposal();
	app_channel_handshake();
	hdr(T_APP_MESSAGE, 0xfffffff0, 0);
	putn(body, sizeof(body));
}

/*
 * A request on an application channel from a sender that is gone before
 * the answer: the site's reply fails to send.  The metadata asks for a
 * response (flag 0x02), and the test's callback gives none, so the site
 * answers with an error.
 */
static void
c_app_request_then_reset(void)
{
	version_proposal();
	app_channel_handshake();
	split = msglen;
	hdr(T_APP_MESSAGE, 16, 0);
	put32(0xffffffff);	/* end marker */
	put32(0);		/* tag */
	put32(0);		/* limit */
	put32(0x02);		/* REPMGR_REQUEST_MSG_TYPE */
	reset = 1;
}

/*
 * A site that asks to join and is gone before the answer.  The
 * request is well formed; the reset makes the site's reply fail to send.
 * (Where a reset discards what the site has not read yet, this proves
 * nothing, and passes.)  The site accepts the request and then tries to
 * reach the new member, so name a loopback port that refuses at once.
 */
static void
c_join_then_reset(void)
{
	static const char host[] = "127.0.0.1";

	version_proposal();
	split = msglen;
	hdr(T_OWN_MSG, 10 + (u_int32_t)sizeof(host), OWN_JOIN_REQUEST);
	put32((u_int32_t)sizeof(host));
	putn(host, sizeof(host));
	put8(0); put8(1);	/* port 1 */
	put32(0);		/* flags */
	reset = 1;
}

/* CONNECT_REJECT from a stranger must not make the site leave. */
static void
c_app_connect_reject(void)
{
	version_proposal();
	app_channel_handshake();
	hdr(T_OWN_MSG, 12, OWN_CONNECT_REJECT);
	put32(0xffffffff);	/* version */
	put32(0xffffffff);	/* gen */
	put32(0);		/* status */
}

/* A heartbeat whose control part is too short. */
static void
c_app_heartbeat_short(void)
{
	version_proposal();
	app_channel_handshake();
	hdr(T_HEARTBEAT, 3, 0);
	put8(0); put8(0); put8(0);
}

static const struct wcase cases[] = {
	{ "RESP_ERROR before any handshake", c_resp_error },
	{ "APP_MESSAGE segment count wraps the size", c_app_msg_wrap },
	{ "OWN_MSG of an unknown type", c_own_unknown },
	{ "JOIN_REQUEST too short", c_join_short },
	{ "REMOVE_REQUEST too short", c_remove_short },
	{ "JOIN_REQUEST with an empty host", c_join_nohost },
	{ "JOIN_REQUEST with a 1000-byte host", c_join_longhost },
	{ "SHARING too short", c_sharing_short },
	{ "SHARING with an unparsable site", c_sharing_badsite },
	{ "HANDSHAKE with an empty rec part", c_handshake_norec },
	{ "PARM_REFRESH on an application channel", c_app_parm_refresh },
	{ "REP_MESSAGE on an application channel", c_app_rep_message },
	{ "RESP_ERROR on an application channel", c_app_resp_error },
	{ "APP_MESSAGE shorter than its metadata", c_app_msg_short },
	{ "APP_MESSAGE segment outside the buffer", c_app_msg_offset },
	{ "APP_MESSAGE of nearly 4 GB", c_app_msg_huge },
	{ "application request, then a reset", c_app_request_then_reset },
	{ "CONNECT_REJECT on an application channel", c_app_connect_reject },
	{ "HEARTBEAT with a short control part", c_app_heartbeat_short },
	/* Last: a well-formed join changes the group for what follows. */
	{ "JOIN_REQUEST, then a reset before the answer", c_join_then_reset },
};
#define	NCASES	(sizeof(cases) / sizeof(cases[0]))

static int
tcp_connect(int port)
{
	struct sockaddr_in sa;
	int fd, i;

	memset(&sa, 0, sizeof(sa));
	sa.sin_family = AF_INET;
	sa.sin_port = htons((u_int16_t)port);
	sa.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
	for (i = 0; i < 50; i++) {
		if ((fd = socket(AF_INET, SOCK_STREAM, 0)) < 0)
			return (-1);
		if (connect(fd, (struct sockaddr *)&sa, sizeof(sa)) == 0)
			return (fd);
		(void)close(fd);
		(void)usleep(100000);
	}
	return (-1);
}

/* Send the built message, then give the site time to act on it. */
static int
send_case(int port)
{
	struct linger lg;
	struct timeval tv;
	u_int8_t buf[64];
	int fd;

	if ((fd = tcp_connect(port)) < 0)
		return (-1);
	if (split != 0) {
		tv.tv_sec = 5;
		tv.tv_usec = 0;
		(void)setsockopt(fd, SOL_SOCKET, SO_RCVTIMEO, &tv, sizeof(tv));
		(void)send(fd, msg, split, MSG_NOSIGNAL);
		(void)recv(fd, buf, sizeof(buf), 0);
	}
	(void)send(fd, msg + split, msglen - split, MSG_NOSIGNAL);
	if (reset) {
		lg.l_onoff = 1;
		lg.l_linger = 0;
		(void)setsockopt(fd, SOL_SOCKET, SO_LINGER, &lg, sizeof(lg));
		(void)close(fd);
		(void)usleep(700000);
	} else {
		(void)usleep(300000);
		(void)close(fd);
	}
	return (0);
}

/* The site is alive if it accepts a connection and answers a proposal. */
static int
site_answers(int port)
{
	u_int8_t buf[9];
	struct timeval tv;
	ssize_t n;
	int fd;

	if ((fd = tcp_connect(port)) < 0)
		return (0);
	msglen = split = 0;
	reset = 0;
	version_proposal();
	tv.tv_sec = 5;
	tv.tv_usec = 0;
	(void)setsockopt(fd, SOL_SOCKET, SO_RCVTIMEO, &tv, sizeof(tv));
	(void)send(fd, msg, msglen, MSG_NOSIGNAL);
	n = recv(fd, buf, sizeof(buf), MSG_WAITALL);
	(void)close(fd);
	return (n == (ssize_t)sizeof(buf) && buf[0] == T_HANDSHAKE);
}

/* The child: one repmgr master.  SIGUSR1 asks it to write a record and exit. */
static volatile sig_atomic_t finish;

static void
on_usr1(int sig)
{
	(void)sig;
	finish = 1;
}

/* Read every byte of every segment, as an application would. */
static volatile u_int32_t sink;

static void
on_message(DB_ENV *env, DB_CHANNEL *ch, DBT *segs, u_int32_t nsegs,
    u_int32_t flags)
{
	u_int32_t i, j;

	(void)env;
	(void)ch;
	(void)flags;
	for (i = 0; i < nsegs; i++)
		for (j = 0; j < segs[i].size; j++)
			sink += ((u_int8_t *)segs[i].data)[j];
}

/* Refuse an allocation no well-formed message needs: see c_app_msg_huge(). */
static void *
site_malloc(size_t n)
{
	if (n >= ((size_t)1 << 30)) {
		errno = ENOMEM;
		return (NULL);
	}
	return (malloc(n));
}

static int
run_site(const char *home, int port)
{
	DB_ENV *env;
	DB_SITE *site;
	DB *db;
	DBT k, d;
	int ret;

	(void)signal(SIGUSR1, on_usr1);
	(void)db_env_set_func_malloc(site_malloc);
	if ((ret = db_env_create(&env, 0)) != 0)
		return (10);
	env->set_errfile(env, stderr);
	(void)env->repmgr_msg_dispatch(env, on_message, 0);
	if ((ret = env->repmgr_site(env, "127.0.0.1", (u_int)port, &site, 0)) != 0)
		return (11);
	(void)site->set_config(site, DB_LOCAL_SITE, 1);
	(void)site->set_config(site, DB_GROUP_CREATOR, 1);
	(void)site->close(site);
	if ((ret = env->open(env, home, DB_CREATE | DB_INIT_LOCK |
	    DB_INIT_LOG | DB_INIT_MPOOL | DB_INIT_REP | DB_INIT_TXN |
	    DB_RECOVER | DB_THREAD, 0)) != 0) {
		fprintf(stderr, "env open: %s\n", db_strerror(ret));
		return (12);
	}
	if ((ret = env->repmgr_start(env, 3, DB_REP_MASTER)) != 0) {
		fprintf(stderr, "repmgr_start: %s\n", db_strerror(ret));
		return (13);
	}
	while (!finish)
		(void)usleep(50000);

	/* The environment must still work: no panic, no lost membership. */
	if ((ret = db_create(&db, env, 0)) != 0 ||
	    (ret = db->open(db, NULL, "t.db", NULL, DB_BTREE,
	    DB_CREATE | DB_AUTO_COMMIT, 0644)) != 0) {
		fprintf(stderr, "site: db open after the cases: %s\n",
		    db_strerror(ret));
		return (20);
	}
	memset(&k, 0, sizeof(k));
	memset(&d, 0, sizeof(d));
	k.data = "k"; k.size = 1;
	d.data = "v"; d.size = 1;
	if ((ret = db->put(db, NULL, &k, &d, 0)) != 0) {
		fprintf(stderr, "site: put after the cases: %s\n",
		    db_strerror(ret));
		return (21);
	}
	(void)db->close(db, 0);
	if ((ret = env->close(env, 0)) != 0)
		return (22);
	return (0);
}

int
main(int argc, char **argv)
{
	pid_t pid;
	size_t i, first, last;
	int failed, port, status;

	if (argc < 3) {
		fprintf(stderr,
		    "usage: repmgr_wire_fuzz <home> <port> [case-number]\n");
		return (2);
	}
	port = atoi(argv[2]);
	first = 0;
	last = NCASES;
	if (argc > 3) {
		first = (size_t)atoi(argv[3]);
		last = first + 1;
	}

	(void)signal(SIGPIPE, SIG_IGN);
	if ((pid = fork()) < 0)
		return (1);
	if (pid == 0)
		_exit(run_site(argv[1], port));

	failed = 0;
	if (!site_answers(port)) {
		printf("repmgr_wire_fuzz: FAIL the site never started\n");
		(void)kill(pid, SIGKILL);
		return (1);
	}
	for (i = first; i < last && i < NCASES; i++) {
		msglen = split = 0;
		reset = 0;
		cases[i].build();
		(void)send_case(port);
		if (waitpid(pid, &status, WNOHANG) == pid) {
			if (WIFSIGNALED(status))
				printf("  case %zu FAIL (site killed by signal "
				    "%d): %s\n", i, WTERMSIG(status),
				    cases[i].name);
			else
				printf("  case %zu FAIL (site exited %d): %s\n",
				    i, WEXITSTATUS(status), cases[i].name);
			printf("repmgr_wire_fuzz: FAIL\n");
			return (1);
		}
		if (!site_answers(port)) {
			printf("  case %zu FAIL (site stopped answering): %s\n",
			    i, cases[i].name);
			failed = 1;
			break;
		}
		printf("  case %zu ok: %s\n", i, cases[i].name);
	}

	(void)kill(pid, failed ? SIGKILL : SIGUSR1);
	if (waitpid(pid, &status, 0) != pid)
		return (1);
	if (!failed && (!WIFEXITED(status) || WEXITSTATUS(status) != 0)) {
		if (WIFSIGNALED(status))
			printf("  FAIL: the site was killed by signal %d at "
			    "the end\n", WTERMSIG(status));
		else
			printf("  FAIL: the site could not write afterwards "
			    "(exit %d)\n", WEXITSTATUS(status));
		failed = 1;
	}
	if (failed) {
		printf("repmgr_wire_fuzz: FAIL\n");
		return (1);
	}
	printf("repmgr_wire_fuzz: PASS (%zu cases)\n", last - first);
	return (0);
}
