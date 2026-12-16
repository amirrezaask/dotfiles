import { useState, useRef, useEffect, type CSSProperties } from "react";
import { createRoot } from "react-dom/client";
import {
  MessageCircleMore,
  CarFront,
  Phone,
  CloudSun,
  Settings,
  HeartPulse,
  Newspaper,
  Flower,
  Music2,
  Landmark,
  ListChecks,
  Timer,
  Images,
  ChevronDown,
  ChevronLeft,
  ChevronRight,
  Heart,
  Zap,
  Eye,
  Hourglass,
  MapPin,
  ArrowDownToLine,
  Home,
  Moon,
  Send,
  Check,
  Code2,
  X,
  CloudRain,
  Cloud,
  ArrowUpRight,
} from "lucide-react";
import { Button } from "./ui/button";
import { Input } from "./ui/input";
import { Progress } from "./ui/progress";
import { Switch } from "./ui/switch";
import css from "../../languages/vice/tokens.css?raw";
import "./style.css";

const apps = {
  WhatUp: [MessageCircleMore, "#20bce4"],
  RydeMe: [CarFront, "#10252b"],
  Music: [Music2, "#19152e"],
  Contacts: [Phone, "#27bc62"],
  Timer: [Timer, "#414660"],
  BuckMe: [Landmark, "#823ff6"],
  Fitness: [HeartPulse, "#ff4979"],
  Gallery: [Images, "#458ac4"],
  Tasks: [ListChecks, "#ff952b"],
  News: [Newspaper, "#d72642"],
  Weather: [CloudSun, "#369bf6"],
  Reminders: [Flower, "#9878d7"],
  Settings: [Settings, "#64677c"],
} as const;
type App = keyof typeof apps | "Home";
const names = Object.keys(apps) as (keyof typeof apps)[];
const people = ["Jason", "Lucia", "Cal", "Boobie", "Raul"];
const places = ["The Rusty Anchor", "Ocean Beach", "Port Gellhorn"];
const workouts = [
  ["Strength", "Upper body", Heart, 72, 44],
  ["Cardio", "Beach run", Zap, 36, 82],
  ["Focus", "Meditation", Eye, 55, 61],
] as const;
function Fitness({ person }: { person: string }) {
  const [active, set] = useState(0);
  const [done, finish] = useState<number[]>([]);
  return (
    <>
      <header>
        <span className="portrait">{person === "Jason" ? "🧔🏻" : "👩🏽"}</span>
        <div>
          <b>{person}</b>
          <small>{done.length ? "Energized" : "Tired & Hungry"}</small>
        </div>
      </header>
      <section>
        <h2>Fitness</h2>
        {workouts.map(([name, detail, Icon, base, time], i) => {
          const progress = done.includes(i) ? 100 : base;
          return (
            <div
              key={name}
              className={"work " + (active === i ? "current" : "")}
              style={
                { "--primary": "var(--chart-" + (i + 1) + ")" } as CSSProperties
              }
            >
              <button onClick={() => set(i)} aria-pressed={i === active}>
                <div>
                  {name} Workout
                  <small>Level {Math.ceil(progress / 25)}/4</small>
                </div>
                <span
                  className="dial"
                  style={{ "--value": progress + "%" } as CSSProperties}
                >
                  <Icon size={20} fill="currentColor" />
                </span>
              </button>
              <div className="window">
                <div>
                  Workout window <Hourglass size={14} />
                </div>
                <Progress aria-label={name + " workout window"} value={time} />
              </div>
              {active === i && (
                <Button
                  variant="ghost"
                  onClick={() =>
                    finish(
                      done.includes(i)
                        ? done.filter((x) => x !== i)
                        : [...done, i],
                    )
                  }
                >
                  {done.includes(i) ? "Undo workout" : "Finish · " + detail}
                  {done.includes(i) ? <Check /> : <ChevronRight />}
                </Button>
              )}
            </div>
          );
        })}
      </section>
    </>
  );
}
function Ride() {
  const [step, set] = useState("Trip Details"),
    [destination, go] = useState(0),
    [ride, pick] = useState(1);
  const fare = [95, 190, 260][ride] + destination * 35;
  const types = ["Standard Ryde", "Premium Ryde", "XL Ryde"];
  const booked = step === "Ryde booked";
  return (
    <>
      <h3>
        <button
          aria-label="Back to trip"
          onClick={() => set("Trip Details")}
          hidden={step === "Trip Details"}
        >
          <ChevronLeft />
        </button>
        {step}
      </h3>
      {["Destination", "Choose Ryde"].includes(step) ? (
        <section>
          {(step === "Destination" ? places : types).map((x, i) => (
            <Button
              key={x}
              variant="secondary"
              onClick={() => {
                if (step === "Destination") go(i);
                else pick(i);
                set("Trip Details");
              }}
            >
              {x}
              <ChevronRight />
            </Button>
          ))}
        </section>
      ) : (
        <>
          <section>
            <article>
              <b>
                <MapPin color="var(--chart-2)" />
                {places[destination]}
              </b>
              <div>
                {["Key Lento", "Vice City", "Gellhorn"][destination]}
                <span>{[2.98, 4.52, 8.13][destination]} mi</span>
              </div>
            </article>
            <article>
              <b>
                <CarFront />
                {types[ride]}
              </b>
            </article>
            <article>
              <b>Cost</b>
              <div className="text-primary">${fare}</div>
            </article>
            {booked && (
              <article>
                <b>
                  <Check />
                  Arriving in 4 min
                </b>
              </article>
            )}
          </section>
          <footer>
            {booked ? (
              <Button onClick={() => set("Trip Details")}>Cancel Ryde</Button>
            ) : (
              <>
                <Button variant="outline" onClick={() => set("Ryde booked")}>
                  Book Ryde (${fare})
                </Button>
                <Button onClick={() => set("Choose Ryde")}>Choose Ryde</Button>
                <Button onClick={() => set("Destination")}>
                  <MapPin />
                  Change Destination
                  <ArrowUpRight className="ml-auto" />
                </Button>
              </>
            )}
          </footer>
        </>
      )}
    </>
  );
}
function Stopwatch() {
  const [elapsed, set] = useState(0),
    [running, start] = useState(false);
  useEffect(() => {
    if (!running) return;
    const origin = Date.now();
    const id = setInterval(() => set(Date.now() - origin), 100);
    return () => clearInterval(id);
  }, [running]);
  return (
    <>
      <article>
        <strong>{(elapsed / 1000).toFixed(1)} s</strong>
      </article>
      <Button
        onClick={() => {
          if (!running) set(0);
          start(!running);
        }}
      >
        {running ? "Stop" : elapsed ? "Restart" : "Start"}
      </Button>
    </>
  );
}
function Other({
  app,
  person,
  open,
}: {
  app: App;
  person: string;
  open: (x: App) => void;
}) {
  const [query, type] = useState(""),
    [selected, select] = useState(0),
    [items, update] = useState<string[]>([]),
    [on, toggle] = useState(false);
  const partner = person === "Jason" ? "Lucia" : "Jason";
  const stories = [
    "Ocean Drive reopens for weekend festival",
    "Manatee spotted near marina",
    "Vice City welcomes night market",
  ];
  if (app === "WhatUp")
    return (
      <>
        <h2>{partner}</h2>
        <article>Meet me at the beach?</article>
        {items.map((x, i) => (
          <article
            key={i}
            className="bg-primary! text-primary-foreground! ml-10"
          >
            {x}
          </article>
        ))}
        <form
          onSubmit={(e) => {
            e.preventDefault();
            if (query.trim()) {
              update([...items, query]);
              type("");
            }
          }}
        >
          <Input
            aria-label="Message"
            value={query}
            onChange={(e) => type(e.target.value)}
            placeholder="Message"
          />
          <Button aria-label="Send">
            <Send />
          </Button>
        </form>
      </>
    );
  if (app === "Gallery")
    return (
      <>
        {["Tidal pools", "Afterglow", "Bay mist"].map((x, i) => (
          <article key={x}>
            <button
              className="w-full text-left"
              aria-expanded={selected === i}
              onClick={() => select(i)}
            >
              <div
                className={"art art" + i}
                style={{ height: selected === i ? 210 : 78 }}
              />
              {x}
            </button>
          </article>
        ))}
      </>
    );
  if (app === "Timer") return <Stopwatch />;
  if (app === "Contacts")
    return (
      <>
        <Input
          placeholder="Search"
          aria-label="Search people"
          onChange={(e) => type(e.target.value)}
        />
        {people
          .filter(
            (x) =>
              x !== person && x.toLowerCase().includes(query.toLowerCase()),
          )
          .map((x) => (
            <Button variant="secondary" key={x} onClick={() => type(x)}>
              {x}
              {query === x ? (
                " · " + ("305-555-010" + people.indexOf(x))
              ) : (
                <ChevronRight />
              )}
            </Button>
          ))}
      </>
    );
  if (app === "BuckMe")
    return (
      <>
        <article className="bank">
          Checking Account<strong>${1250 - selected}</strong>
        </article>
        <article>
          Family Savings<strong>${selected}</strong>
          <Progress value={selected / 12.5} aria-label="Savings goal" />
        </article>
        <Button
          disabled={selected >= 1250}
          onClick={() => select(selected + 50)}
        >
          Save $50
        </Button>
      </>
    );
  if (app === "Weather")
    return places.map((x, i) => {
      const Icon = [CloudSun, Cloud, CloudRain][i];
      return (
        <Button key={x} variant="secondary" onClick={() => select(i)}>
          <Icon />
          {x} · {69 + i}°
          {selected === i ? " " + ["Fair", "Cloudy", "Rain"][i] : ""}
        </Button>
      );
    });
  if (app === "News")
    return stories.map((x, i) => (
      <article key={x}>
        <button onClick={() => select(i)}>{x}</button>
        <small>VCN</small>
        {selected === i && (
          <p>
            {
              [
                "Traffic returns Monday after three nights of live music.",
                "Boaters are keeping a lookout in the shallow channel.",
                "Local vendors open their stalls at sunset every Friday.",
              ][i]
            }
          </p>
        )}
      </article>
    ));
  if (app === "Music")
    return (
      <>
        <article className="bank">
          <Music2 size={54} />
          <strong>{["Ocean Drive", "Sunset", "After Hours"][selected]}</strong>
          Vice FM
        </article>
        <Button onClick={() => select((selected + 1) % 3)}>
          Next track <ChevronRight />
        </Button>
      </>
    );
  if (app === "Settings")
    return (
      <>
        <article>{person} · iFruit</article>
        <article>
          <div>
            Silent mode
            <Switch
              aria-label="Silent mode"
              checked={on}
              onCheckedChange={toggle}
            />
          </div>
        </article>
        <Button variant="secondary" onClick={() => open("Contacts")}>
          Contacts
          <ChevronRight />
        </Button>
      </>
    );
  return (
    app === "Tasks"
      ? ["Pick up groceries", "Fill up the car", "Meet " + partner]
      : ["Check messages", "Finish workout", "Book a ride", "Check savings"]
  ).map((x, i) => (
    <Button
      variant="secondary"
      key={x}
      onClick={() =>
        app === "Tasks"
          ? update(
              items.includes(x) ? items.filter((y) => x !== y) : [...items, x],
            )
          : open((["WhatUp", "Fitness", "RydeMe", "BuckMe"] as const)[i])
      }
    >
      {x}
      {items.includes(x) ? <Check /> : <ChevronRight />}
    </Button>
  ));
}
function PhoneDemo({ initial, person }: { initial: App; person: string }) {
  const [app, open] = useState(initial),
    [label, show] = useState("WhatUp");
  const Icon = app === "Home" ? Home : apps[app][0];
  return (
    <div className="demo">
      <div className={"phone " + (person === "Lucia" ? "rose" : "")}>
        <div
          key={app}
          className={
            "screen dd-vice " +
            (["Settings", "News", "Contacts", "Gallery", "BuckMe"].includes(app)
              ? "light"
              : "dark")
          }
          data-vice={app === "RydeMe" ? "ride" : app.toLowerCase()}
        >
          {app === "Home" ? (
            <div className="launcher">
              <div className="clock">
                5:14 am
                <span>
                  <Moon size={16} fill="white" />
                  69°
                </span>
              </div>
              <button className="reminder" onClick={() => open("Reminders")}>
                <b>
                  <Flower fill="#ed91cb" />
                  Reminders
                </b>
                4 Notifications
              </button>
              <div className="gridApps">
                {names.map((name) => {
                  const [Glyph, color] = apps[name];
                  return (
                    <button
                      key={name}
                      data-highlight={label === name}
                      title={name}
                      aria-label={name}
                      style={{ backgroundColor: color }}
                      onMouseEnter={() => show(name)}
                      onFocus={() => show(name)}
                      onClick={() => open(name)}
                    >
                      {["WhatUp", "RydeMe", "Tasks"].includes(name) && <i />}
                      <Glyph
                        size={27}
                        strokeWidth={2.6}
                        color={name === "RydeMe" ? "#59ffda" : "white"}
                      />
                    </button>
                  );
                })}
              </div>
              <span className="hint">{label}</span>
            </div>
          ) : app === "Fitness" ? (
            <Fitness person={person} />
          ) : app === "RydeMe" ? (
            <Ride />
          ) : (
            <>
              <h3>{app}</h3>
              <section>
                <Other app={app} open={open} person={person} />
              </section>
            </>
          )}
        </div>
        <button
          className="home"
          aria-label="Home screen"
          onClick={() => open("Home")}
        />
      </div>
      <label className="selector">
        <Icon size={16} />
        {app === "Home" ? "Home Screen" : app}
        <ChevronDown size={15} />
        <select
          aria-label={"App for " + initial + " preview"}
          value={app}
          onChange={(e) => open(e.target.value as App)}
        >
          {["Home", ...names].map((x) => (
            <option key={x}>{x}</option>
          ))}
        </select>
      </label>
    </div>
  );
}
function Showcase() {
  const [person, set] = useState("Jason");
  const modal = useRef<HTMLDialogElement>(null);
  return (
    <>
      <nav>
        <div className="brand">
          <em>VI</em>Vice Mobile
        </div>
        <div className="tabs">
          {["Jason", "Lucia"].map((name) => (
            <Button
              variant="ghost"
              key={name}
              aria-pressed={person === name}
              onClick={() => set(name)}
            >
              {name}
            </Button>
          ))}
        </div>
        <Button
          variant="ghost"
          className="source"
          onClick={() => modal.current?.showModal()}
        >
          <Code2 />
          Theme CSS
        </Button>
      </nav>
      <main key={person}>
        {(["Home", "Fitness", "RydeMe"] as const).map((x) => (
          <PhoneDemo key={x} initial={x} person={person} />
        ))}
      </main>
      <dialog ref={modal}>
        <div>
          <b>Vice Mobile · shadcn/ui</b>
          <Button
            variant="ghost"
            aria-label="Close"
            onClick={() => modal.current?.close()}
          >
            <X />
          </Button>
        </div>
        <p>
          Import tokens.css and add <code>dd-vice</code> to the root. Add{" "}
          <code>dark</code> for dark mode.
        </p>
        <pre>{css}</pre>
        <a
          download="tokens.css"
          href={"data:text/css;charset=utf-8," + encodeURIComponent(css)}
        >
          <ArrowDownToLine size={17} /> Download CSS
        </a>
      </dialog>
    </>
  );
}
createRoot(document.getElementById("root")!).render(<Showcase />);
