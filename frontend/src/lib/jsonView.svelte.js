/** The JSON popup, one for the whole app: showJson(value) opens it (a JSON variation's value, formatted). */
export const jsonView = $state({ value: undefined, open: false })

export function showJson(value) {
  jsonView.value = value
  jsonView.open = true
}
