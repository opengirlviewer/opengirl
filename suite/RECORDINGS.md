# Recordings: what they show and what is left out

**A recording can show who was there.** Names are replaced, but people can still be recognized by their clothes, their
skin and the shape of their body. Treat a recording like a photo of the people around you: keep it for yourself and do
not post it.

A recording is a file on your PC. OpenGirl does not send it anywhere.

## What it still shows

- **How people look.** Their shape, their height and the objects they wear, with the objects' IDs and pictures. The
  pictures of their bodies (skin, tattoos, painted-on clothes) are in the files too, sealed with a key of your Windows
  user. Somebody who knows an avatar, who made one of the things it wears, or who noted the IDs of worn things that
  evening, can recognize it.
- **Who made the pictures and meshes.** Second Life writes into every mesh and into most pictures which account
  uploaded it, and when. That can be looked up. So if somebody there, or you, wore or showed something of their own
  making (a print on a shirt, a photo on a board, a picture in a HUD), that person can be found by name. The same goes
  for a board that shows somebody's profile picture.
- **Where you were.** Every place you were in while recording, in order: the region's ID and its position on the grid,
  its ground, and the objects that stood there, with their IDs. Anybody can look a place up on the map. Whose the land
  and the objects are is not in the file, but anybody who goes there can see it, and the owner may be able to tell
  from the objects roughly when it was recorded.
- **What happened there.** Where everyone stood and moved, your camera and the movement keys you held, the animations
  and the sounds.
- **What is written in a picture or said in a sound.** A name on a sign or a poster is part of the picture; a gesture
  can call a DJ by name. The IDs of pictures and sounds stay.
- **When.** The day the recording began, by the clock of Greenwich. The region's clock also gives its place in the
  four-hour Second Life day, so together they leave six possible times on that day, each to the minute. Where a
  region's day is not four hours long, the sun's position can rule out some of the six. The file on your disk also has
  a date and time of its own, and a zip file keeps them.
- **Who may have been there.** Somebody who knows the place and the time, who was there, or who looks into the public
  event calendar, can guess who the avatars are.

About you:

- **Which avatar is yours.**
- **Your HUDs**, although nobody else there could see them.
- **Your friends, as stand-ins.** How many were online, when they came and went, and which of the people there are
  your friends.
- **Who wrote to whom, and when**, without the words: chat (whispered, said or shouted), instant messages, offers, and
  who joined or left a group chat.
- **The shape of your inventory.** How many folders and things you have, how they lie in each other, their kinds,
  rights and prices, and which of them you wear.
- **What objects asked you.** That a menu, a link or a question came, from which object, and when. For a search for
  people: when, and how many were found.
- **Roughly how far you live from Linden's servers.** The times of the packets show how long they were on their way.
- **What your PC knew already.** For each mesh, whether it came from the web or from your own disk.
- **That two recordings come from the same PC.** Each recording carries the fingerprint of the key that seals its
  files, and that key is the same for all recordings of one Windows user on one PC. The inventory's shape shows it,
  too.
- **The file's name.** The word you typed for the place, the day, and the number of the recording on that day.

To leave the others out, record in a place where you are alone. What is said here about you is in it all the same.

## What is left out

The recorder writes only what is on its list. A message or an event of a kind it does not know is left out; a web
answer it does not know is emptied, and only its cleaned address, its type and the time stay. Inside the kinds it
knows, a text or a field name that is not on the list becomes a stand-in such as txt#12, and behind such a field name
a number becomes 0 and a yes becomes a no.

- Chat, instant messages, the words you searched for and the text that hovers over objects: emptied.
- People's names: a person becomes "Avatar P0003", for example. The same person has the same stand-in all through one
  recording, so a replay still works.
- The names and descriptions of objects, parcels, groups and regions: stand-ins such as txt#12.
- The IDs of people, groups and sessions, and of your own inventory items and folders: stand-ins.
- The IDs of the pictures on an avatar's body itself (skin, tattoos, painted-on clothes): stand-ins, also in the names
  of the files beside the recording. Clothes and hair that are objects keep theirs.
- The session's access links and the numbers of chat channels: stand-ins.
- Whose the land and the objects are, and whether that is a person or a group: left out.
- The asset IDs in the lists of your inventory: the null ID.
- Your internet address and your money are not in it.

The filter can also miss something. That is one more reason to keep a recording for yourself.

## The files of a recording

`<name>.nrpcap` (the recording), `.idx` (where its frames begin), `.meshfetch.jsonl` and `.rendermaterials.jsonl`
(what was loaded, and when), `.assets.manifest` (the list of the pictures, meshes and animations) and the folder
`.assets` (these files themselves, sealed with a key of your Windows user). Sounds that were loaded are in the
recording itself, sealed the same way.

## Older recordings

All this is true for recordings made with OpenSuite v0.7.4.1 or later. Older ones hold more, among other things your
session's access links. Keep them for yourself, too, and never give one away while you are still logged in.

## In a replay

Where a region's day is not four hours long, the sun stands somewhere else than it did.

Packets that were lost on the way that evening are not in the file, and nothing in it shows that they are missing.
