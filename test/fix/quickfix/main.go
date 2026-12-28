// The independent end of the socket. Only readiness, the cut and disconnects
// are coordinated over pipes. Order and execution IDs travel over FIX.
package main

import (
	"bufio"
	"crypto/tls"
	"fmt"
	"log"
	"net"
	"os"
	"strings"

	fix "github.com/quickfixgo/quickfix"
	"github.com/quickfixgo/quickfix/store/file"
)

func check(err error) {
	if err != nil {
		log.Fatal(err)
	}
}

type peer struct {
	id       fix.SessionID
	scenario string
	orders   int
	rejected bool
}

func (p *peer) OnCreate(id fix.SessionID)         { p.id = id }
func (p *peer) OnLogon(fix.SessionID)             { fmt.Println("up") }
func (p *peer) OnLogout(fix.SessionID)            { fmt.Println("down", p.orders) }
func (*peer) ToAdmin(*fix.Message, fix.SessionID) {}
func (p *peer) ToApp(m *fix.Message, _ fix.SessionID) error {
	// QuickFIX builds the length and checksum after this callback.
	switch p.scenario {
	case "bad-id":
		m.Header.SetString(49, "OTHER")
	case "low":
		m.Header.SetInt(34, 1)
	}
	return nil
}

func (p *peer) FromAdmin(m *fix.Message, _ fix.SessionID) fix.MessageRejectError {
	kind, _ := m.Header.GetString(35)
	switch kind {
	case "3":
		reason, _ := m.Body.GetInt(373)
		ref, _ := m.Body.GetInt(45)
		tag, _ := m.Body.GetInt(371)
		if p.scenario != "bad-id" || reason != 9 || ref != 2 || tag != 49 || p.rejected {
			log.Fatal("unexpected Reject")
		}
		p.rejected = true
	case "5":
		text, _ := m.Body.GetString(58)
		if p.scenario == "bad-id" && (!p.rejected || text != "CompID problem") {
			log.Fatal("missing CompID Reject or Logout reason")
		}
		if p.scenario == "low" && text != "MsgSeqNum too low, expecting 2 but received 1" {
			log.Fatal("wrong Logout reason")
		}
		// Only initiators get a LogoutTimeout in session_factory.go.
		// A QuickFIX acceptor initiating Logout may close before our reply.
		if !strings.HasPrefix(p.scenario, "peer-") {
			fmt.Println("logout")
		}
	case "4":
		if p.scenario == "gap" && p.orders == 10 {
			seq, _ := m.Header.GetInt(34)
			next, _ := m.Body.GetInt(36)
			gap, _ := m.Body.GetBool(123)
			dup, _ := m.Header.GetBool(43)
			if !gap || !dup || seq != 12 || next < 22 {
				log.Fatal("wrong gap fill")
			}
			p.orders = 20
		}
	}
	return nil
}

func (p *peer) FromApp(m *fix.Message, _ fix.SessionID) fix.MessageRejectError {
	kind, _ := m.Header.GetString(35)
	id, err := m.Body.GetInt(11)
	check(err)
	dup, _ := m.Header.GetBool(43)
	replay := (p.scenario == "cut" || p.scenario == "restore") && id > 10 && id <= 20
	if kind != "D" || id != p.orders+1 || dup != replay || m.Header.Has(122) != replay {
		log.Fatalf("expected order %d, got %s id %d, PossDup=%t", p.orders+1, kind, id, dup)
	}
	if id%10 == 0 {
		g := fix.NewRepeatingGroup(78, fix.GroupTemplate{fix.GroupElement(79), fix.GroupElement(80)})
		check(m.Body.GetGroup(g))
		if g.Len() != 2 {
			log.Fatal("expected two allocations")
		}
		for i, account := range []string{"left", "right"} {
			name, _ := g.Get(i).GetString(79)
			qty, _ := g.Get(i).GetInt(80)
			if name != account || qty != 50 {
				log.Fatal("wrong allocation")
			}
		}
	}
	p.orders = id
	if !replay {
		p.report(id)
	}
	if p.scenario == "traffic" && id == 1000 {
		p.news()
	}
	return nil
}

func (p *peer) report(id int) {
	m := fix.NewMessage()
	m.Header.SetString(35, "8")
	for _, tag := range []fix.Tag{11, 17, 37} {
		m.Body.SetInt(tag, id)
	}
	if p.id.BeginString == "FIX.4.2" {
		m.Body.SetInt(20, 0)
	}
	m.Body.SetString(55, "ABC")
	m.Body.SetInt(54, 1)
	m.Body.SetInt(151, 100)
	for _, tag := range []fix.Tag{150, 39, 14, 6} {
		m.Body.SetInt(tag, 0)
	}
	check(fix.SendToTarget(m, p.id))
}

// Neither orders nor reports allow RawData. News does. Send it this way
// round because QuickFIX/Go's parser only handles embedded SOH in XmlData.
func (p *peer) news() {
	m := fix.NewMessage()
	m.Header.SetString(35, "B")
	m.Body.SetString(148, "Test")
	lines := fix.NewRepeatingGroup(33, fix.GroupTemplate{fix.GroupElement(58)})
	lines.Add().SetString(58, "one")
	lines.Add().SetString(58, "two")
	m.Body.SetGroup(lines)
	const data = "a\x01b\x01c"
	m.Body.SetInt(95, len(data))
	m.Body.SetString(96, data)
	check(fix.SendToTarget(m, p.id))
}

type trace struct{}

func (t trace) Create() (fix.Log, error)                        { return t, nil }
func (t trace) CreateSessionLog(fix.SessionID) (fix.Log, error) { return t, nil }
func (trace) OnEvent(s string)                                  { log.Print(s) }
func (trace) OnEventf(s string, args ...any)                    { log.Printf(s, args...) }
func (trace) OnIncoming(b []byte)                               { log.Print("< ", strings.ReplaceAll(string(b), "\x01", "|")) }
func (trace) OnOutgoing(b []byte)                               { log.Print("> ", strings.ReplaceAll(string(b), "\x01", "|")) }

func main() {
	log.SetFlags(0)
	version, scenario, port, dir, spec := os.Args[1], os.Args[2], os.Args[3], os.Args[4], os.Args[5]
	p := &peer{scenario: scenario}
	var listener net.Listener
	var err error
	if port == "0" {
		// The acceptor checks the configured port against the actual socket,
		// so reserve it first and pass the same listener back to Start.
		listener, err = net.Listen("tcp4", "127.0.0.1:0")
		check(err)
		port = fmt.Sprint(listener.Addr().(*net.TCPAddr).Port)
	}
	dict := "DataDictionary=" + spec + "/" + strings.ReplaceAll(version, ".", "") + ".xml"
	if version == "FIXT.1.1" {
		dict = "DefaultApplVerID=9\nTransportDataDictionary=" + spec + "/FIXT11.xml\nAppDataDictionary=" + spec + "/FIX50SP2.xml"
	}
	if scenario == "reset" {
		dict += "\nResetOnLogon=Y"
	}
	config := fmt.Sprintf(`[DEFAULT]
SocketAcceptHost=127.0.0.1
SocketAcceptPort=%s
SocketConnectHost=127.0.0.1
SocketConnectPort=%s
ReconnectInterval=100ms
HeartBtInt=30
FileStorePath=%s
FileStoreSync=N
%s
[SESSION]
BeginString=%s
SenderCompID=GO
TargetCompID=ML
`, port, port, dir, dict, version)
	settings, err := fix.ParseSettings(strings.NewReader(config))
	check(err)
	store := file.NewStoreFactory(settings)
	if listener != nil {
		a, err := fix.NewAcceptor(p, store, settings, trace{})
		check(err)
		a.SetNewListenerCallback(func(string, *tls.Config) (net.Listener, error) { return listener, nil })
		check(a.Start())
	} else {
		i, err := fix.NewInitiator(p, store, settings, trace{})
		check(err)
		check(i.Start())
	}
	fmt.Println(port)
	in := bufio.NewScanner(os.Stdin)
	for in.Scan() {
		if in.Text() != "burst" {
			log.Fatal("unexpected command")
		}
		for id := 11; id <= 20; id++ {
			p.report(id)
		}
		fmt.Println("sent")
	}
	check(in.Err())
}
