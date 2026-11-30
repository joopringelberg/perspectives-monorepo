export const captureLogs = () => {
  const messages = [];
  const original = console.log;
  console.log = (...args) => {
    messages.push(args.map(String).join(" "));
  };
  return {
    read: () => messages.slice(),
    restore: () => {
      console.log = original;
    }
  };
};
